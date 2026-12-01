{-# LANGUAGE QuasiQuotes #-}

module Test.Driver.DeclarationsTests (test) where

import Control.Monad
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Effectful
import Effectful.Console.ByteString (runConsole)
import Effectful.Environment (runEnvironment)
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.FileSystem (runFileSystem)
import Effectful.FileSystem.IO.ByteString qualified as FileSystem
import System.OsPath (OsPath, osp, (</>))
import System.OsPath qualified as OsPath
import Test.Tasty

import CLI.Cmd.Generate (GenerateOptions (..), OutputFormat (..), runGenerate)
import CLI.Error
import Core.Model.Inventory
import Core.Model.InventoryVariable
import Driver.Declarations
import Parser.V1.Types
import Test.Utils

test :: TestTree
test =
  testGroup
    "Driver.Declarations"
    [ testThat "The declared fixture loads" testLoadsDeclaredFixture
    , testThat "All the errors are reported together" testAllErrorsReported
    , testThat "generate -i writes the value description for cloud b" $
        assertPolicyHas "b" "\"10.3.0.0/24\" # DB (site 3)"
    , testThat "generate -i writes the declared description for cloud a" $
        assertPolicyHas "a" "\"10.1.0.0/24\" # Database cluster"
    , testThat "generate -i stops when variables.kdl is missing" $
        assertGenerateFails [osp|./test/fixtures/inventory-absent|] (ErrorCode 607)
    , testThat "generate -i stops when the directory is missing" $
        assertGenerateFails [osp|./test/fixtures/no-such-inventory|] (ErrorCode 596)
    ]

declaredFixture :: OsPath
declaredFixture = [osp|./test/fixtures/inventory-declared|]

declaredDefinitions :: TestEff Declarations
declaredDefinitions = partitionDeclarations <$> assertParseDocument "test/fixtures/declared-services.kdl"

descriptionIn :: List (Tuple2 Text Text) -> VariableName -> List Inventory -> Maybe (Maybe Text)
descriptionIn attributes variable inventories = do
  inventory <- find (\i -> i.attributes == Map.fromList attributes) inventories
  (.description) <$> Map.lookup variable inventory.vars

testLoadsDeclaredFixture :: TestEff Unit
testLoadsDeclaredFixture = do
  inventories <- declaredDefinitions >>= loadCheckedInventories declaredFixture
  assertEqual "Four inventories" 4 (length inventories)
  assertEqual
    "cloud-b/prod keeps its own description"
    (Just (Just "DB (site 3)"))
    (descriptionIn [("cloud", "b"), ("env", "prod")] "db-cidr" inventories)
  assertEqual
    "cloud-a/prod gets the declared description"
    (Just (Just "Database cluster"))
    (descriptionIn [("cloud", "a"), ("env", "prod")] "db-cidr" inventories)

-- | Load a temporary inventory directory with the given files.
loadTempInventory :: List (Tuple2 FilePath Text) -> TestEff (Either (NonEmpty CLIError) (List Inventory))
loadTempInventory files = do
  definitions <- declaredDefinitions
  withTempTree files $ \dir ->
    runCapturingErrors (loadCheckedInventories dir definitions & runFileSystem)

testAllErrorsReported :: TestEff Unit
testAllErrorsReported = do
  let declarations =
        """
        variables {
          var "cache-fqdn" {
            type "fqdn"
            description "Cache"
          }
          var "db-cidr" {
            type "cidr"
            description "Database"
          }
        }
        """
  let inventory =
        """
        inventory cloud="a" {
          var "cache-fqdn" {
            value #null
          }
          var "db-cidr" {
            value "10.0.0.0/24"
          }
          var "other-fqdn" {
            value "other.example.com"
          }
        }
        """
  loadTempInventory [("variables.kdl", declarations), ("a.kdl", inventory)]
    >>= assertErrorCodes [ErrorCode 641, ErrorCode 664]

-- | Run 'runGenerate' for cilium and env prod on the given cloud and
-- inventory directory, write to the output directory, and capture the errors.
runCiliumGenerate :: Text -> OsPath -> OsPath -> TestEff (Either (NonEmpty CLIError) Unit)
runCiliumGenerate cloud inventoryDir outputDir =
  runGenerate
    GenerateOptions
      { quiet = True
      , versionStamp = False
      , format = CiliumFormat
      , outputDir
      , contextFilters = []
      , cloud = Just cloud
      , region = Nothing
      , environment = Just "prod"
      , inventory = Just inventoryDir
      , inputs = [[osp|test/fixtures/declared-services.kdl|]]
      }
    & runFileSystem
    & runConsole
    & runEnvironment
    & runErrorNoCallStack
    & runEff
    & liftIO

-- | Generate the Cilium policies of the declared fixture for the cloud, and
-- assert that the policy of app holds the text.
assertPolicyHas :: Text -> Text -> TestEff Unit
assertPolicyHas cloud expected =
  withTempTree [] $ \outputDir -> do
    runCiliumGenerate cloud declaredFixture outputDir >>= assertRight "generate succeeds"
    policyPath <- OsPath.decodeUtf (outputDir </> [osp|app-network-policy.yaml|])
    policy <- T.decodeUtf8 <$> FileSystem.readFile policyPath
    assertBool ("The policy has " <> T.unpack expected <> ":\n" <> T.unpack policy) (T.isInfixOf expected policy)

assertGenerateFails :: OsPath -> ErrorCode -> TestEff Unit
assertGenerateFails inventoryDir code =
  withTempTree
    []
    ( runCiliumGenerate "b" inventoryDir
        >=> assertErrorCodes [code]
    )
