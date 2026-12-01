{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

module Test.Utils
  ( TestEff
  , runTestEff
  , testThat
  , assertEqual
  , assertBool
  , assertFailure
  , assertJust
  , assertNothing
  , assertRight
  , assertLeft
  , diffCmd
  , assertParse
  , assertParseDocument
  , assertParseError
  , assertDecodeError
  , runCapturingErrors
  , onPremisesInventory
  , withTempTree
  , copyFixtureTree
  , mkInventoryFile
  , assertErrorCodes
  , genAttributes
  , variableNames
  , smallListOf
  , genInventoryVariable
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Effectful
import Effectful.Error.Static (Error, runErrorNoCallStack, runErrorWith)
import Effectful.FileSystem
import Effectful.FileSystem.IO.ByteString qualified as Filesystem
import Effectful.Temporary (runTemporary, withSystemTempDirectory)
import GHC.Stack
import KDL
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.OsPath (OsPath, osp)
import System.OsPath qualified as OsPath
import Test.Tasty (TestTree)
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.HUnit qualified as Test
import Test.Tasty.QuickCheck (Gen, choose, elements, frequency, vectorOf)

import CLI.Error
import Core.Model.Inventory (InventoryFile (..))
import Core.Model.Inventory.Aggregated (AggregatedInventory, mergeInventories)
import Core.Model.Inventory.Selector (Selector (..))
import Core.Model.InventoryVariable (InventoryVariable (..), VariableName)
import Core.Variable
import Driver.Inventory (getInventories)
import Parser (parseKitabDocument)
import Parser.V1.Types

type TestEff a =
  Eff
    [ FileSystem
    , Error (NonEmpty CLIError)
    , IOE
    ]
    a

runTestEff :: HasCallStack => TestEff a -> IO a
runTestEff action =
  action
    & runFileSystem
    & runErrorWith handleTestError
    & runEff
  where
    handleTestError :: IOE :> es => CallStack -> NonEmpty CLIError -> Eff es b
    handleTestError cs errs = do
      let prettyCS = unlines $ map formatFunCall (getCallStack cs)
      -- liftIO $ BS8.hPutStrLn stderr ("\n" <> BS8.pack )
      let message =
            concatMap (T.unpack . display) errs
              <> "\n"
              <> "\t"
              <> prettyCS
      liftIO $ HUnit.assertFailure ("Test failure.\n\t" <> message)
    formatFunCall :: Tuple2 String SrcLoc -> String
    formatFunCall (fun, SrcLoc {..}) =
      fun
        ++ " at "
        ++ srcLocFile
        ++ ":"
        ++ show srcLocStartLine
        ++ ":"
        ++ show srcLocStartCol

testThat :: HasCallStack => String -> TestEff Unit -> TestTree
testThat name assertion =
  Test.testCase name $ runTestEff assertion

assertEqual :: (Eq a, HasCallStack, Show a) => String -> a -> a -> TestEff Unit
assertEqual message expected actual = liftIO $ Test.assertEqual message expected actual

assertBool :: HasCallStack => String -> Bool -> TestEff Unit
assertBool message assertion = liftIO $ Test.assertBool message assertion

assertFailure :: HasCallStack => String -> TestEff a
assertFailure = liftIO . Test.assertFailure

assertJust :: HasCallStack => String -> Maybe a -> TestEff a
assertJust _ (Just a) = pure a
assertJust message Nothing = liftIO $ Test.assertFailure message

assertNothing :: HasCallStack => String -> Maybe a -> TestEff Unit
assertNothing message (Just _) = liftIO $ Test.assertFailure message
assertNothing _ Nothing = pure ()

assertRight :: (HasCallStack, Show a) => String -> Either a b -> TestEff b
assertRight _ (Right b) = pure b
assertRight message (Left a) = liftIO . Test.assertFailure $ message <> ". Found " <> show a

assertParseDocument :: HasCallStack => FilePath -> TestEff (List (Declaration Var))
assertParseDocument filePath = do
  content <- Filesystem.readFile filePath
  case parseKitabDocument filePath (T.decodeUtf8 content) of
    Left decodeError -> assertFailure (T.unpack $ renderDecodeError decodeError)
    Right result -> pure result

assertParseError :: HasCallStack => FilePath -> Text -> TestEff Unit
assertParseError filePath prettyError = do
  content <- Filesystem.readFile filePath
  case parseKitabDocument filePath (T.decodeUtf8 content) of
    Left decodeError
      | KDL.renderDecodeError decodeError == prettyError -> pure ()
    Left actual -> assertFailure (T.unpack ("Expected " <> T.show (T.lines prettyError) <> " but got " <> T.show (T.lines $ KDL.renderDecodeError actual)))
    Right actual -> assertFailure (T.unpack ("Expected " <> prettyError <> " but got " <> T.pack (show actual)))

assertParse :: HasCallStack => DocumentDecoder a -> FilePath -> TestEff a
assertParse decoder filePath =
  liftIO (KDL.decodeFileWith decoder filePath) >>= \case
    Left decodeError -> assertFailure (T.unpack $ renderDecodeError decodeError)
    Right result -> pure result

-- | Assert that decoding fails, returning the rendered error for inspection.
-- The dual of 'assertParse', for negative parser tests.
assertDecodeError :: HasCallStack => DocumentDecoder a -> FilePath -> TestEff Text
assertDecodeError decoder filePath =
  liftIO (KDL.decodeFileWith decoder filePath) >>= \case
    Left decodeError -> pure (renderDecodeError decodeError)
    Right _ -> assertFailure ("Expected parse failure for " <> filePath <> " but parsing succeeded")

-- | Run an error-accumulating effectful action, capturing the thrown errors
-- instead of letting the 'TestEff' harness fail the test. For testing
-- validators and resolvers that throw 'NonEmpty CLIError' on the failure path.
runCapturingErrors
  :: Eff [Error (NonEmpty CLIError), IOE] a
  -> TestEff (Either (NonEmpty CLIError) a)
runCapturingErrors action = liftIO (runEff (runErrorNoCallStack action))

assertLeft :: HasCallStack => String -> Either a b -> TestEff a
assertLeft description (Right _b) = liftIO $ Test.assertFailure description
assertLeft _ (Left a) = pure a

diffCmd :: String -> String -> List String
diffCmd ref new = ["diff", "-u", ref, new]

-- | The on-premises inventory of the "inventory-absent" fixture, for the given env
onPremisesInventory :: Text -> TestEff AggregatedInventory
onPremisesInventory env = do
  inventories <- getInventories [osp|./test/fixtures/inventory-absent|]
  pure $ mergeInventories (Selector (Just "on-premises")) (Selector Nothing) (Selector (Just env)) inventories

-- | Run the action on a temporary directory that holds the given files.
-- Each file is a path relative to the directory, and its content.
withTempTree :: List (Tuple2 FilePath Text) -> (OsPath -> TestEff a) -> TestEff a
withTempTree files action =
  runTemporary . withSystemTempDirectory "kitab-test" $ \dir -> do
    forM_ files $ \(relativePath, content) -> do
      let filePath = dir </> relativePath
      createDirectoryIfMissing True (takeDirectory filePath)
      Filesystem.writeFile filePath (T.encodeUtf8 content)
    osDir <- OsPath.encodeUtf dir
    raise (action osDir)

-- | Read all the files under a fixture directory, as input for 'withTempTree'.
copyFixtureTree :: FilePath -> TestEff (List (Tuple2 FilePath Text))
copyFixtureTree root = go root
  where
    go dir = do
      names <- listDirectory dir
      concatForM names $ \name -> do
        let path = dir </> name
        isDirectory <- doesDirectoryExist path
        if isDirectory
          then go path
          else do
            content <- Filesystem.readFile path
            pure [(makeRelative root path, T.decodeUtf8 content)]

-- | An inventory file with the given path, attributes and variables.
mkInventoryFile :: Text -> List (Tuple2 Text Text) -> List InventoryVariable -> InventoryFile
mkInventoryFile path attributes varList = InventoryFile {path, attributes = Map.fromList attributes, varList}

-- | Assert that the action failed with exactly these error codes, in order.
assertErrorCodes :: HasCallStack => List ErrorCode -> Either (NonEmpty CLIError) a -> TestEff Unit
assertErrorCodes expected result = do
  errors <- assertLeft ("Expected the errors " <> show expected) result
  assertEqual "Error codes" expected (map (.errorCode) (NE.toList errors))

-- | Inventory attributes for property tests. Each key is absent or has one
-- of two values.
genAttributes :: Gen (Map Text Text)
genAttributes = do
  pairs <- forM [("cloud", ["a", "b"]), ("env", ["prod", "dev"]), ("region", ["r"])] $ \(key, values) ->
    elements (Nothing : map (\value -> Just (key, value)) values)
  pure (Map.fromList (catMaybes pairs))

-- | A small pool of names, so that names collide often.
variableNames :: List VariableName
variableNames = ["v1", "v2", "v3", "v4"]

-- | Lists of 0 to 4 elements, so that names collide often.
smallListOf :: Gen a -> Gen (List a)
smallListOf gen = choose (0, 4) >>= (`vectorOf` gen)

-- | A variable with a name of 'variableNames', a value that is valid or not
-- for each built-in type (or #null), and sometimes its own description.
genInventoryVariable :: Gen InventoryVariable
genInventoryVariable = do
  name <- elements variableNames
  value <- frequency [(1, pure Nothing), (3, Just <$> elements ["a.example.com", "10.0.0.0/24", "x_y", "10.0.0.1"])]
  description <- elements [Nothing, Just "Own"]
  pure InventoryVariable {name, value, description}
