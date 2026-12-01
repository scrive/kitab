{-# LANGUAGE QuasiQuotes #-}

module Test.InventoryTests where

import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Effectful.FileSystem (runFileSystem)
import GHC.Stack
import KDL qualified
import System.FilePath qualified as FilePath
import System.OsPath
import System.OsPath qualified as OsPath
import Test.Tasty
import Test.Tasty.QuickCheck

import CLI.Error (ErrorCode (..), variableNotFound)
import Core.Model.CIDRSet
import Core.Model.Inventory
import Core.Model.Inventory.Aggregated
import Core.Model.Inventory.Selector
import Core.Model.InventoryVariable
import Core.Model.Service
import Core.Quote (quote)
import Core.Variable
import Driver.Inventory
import Driver.Variable
import Parser.V1.Service
import Parser.V1.Types
import Test.Utils

test :: TestTree
test =
  testGroup
    "Inventory"
    [ testGroup
        "Merge"
        [ testProperty "A variable comes from the most specific matching inventory, else the first one" $
            checkCoverage (forAll genMergeCase propMostSpecificWins)
        ]
    , testThat
        "Collecting inventories from filesystem"
        testCollectingInventoriesFromFileSystem
    , testThat "Variables are resolved via inventory" testResolvingVariableFromInventory
    , testThat
        "Inventories detected from filesystem are merged"
        testInventoryMergeFromFileSystem
    , testGroup
        "Absent values"
        [ testThat "value #null is parsed and overrides in both directions" testAbsentValuesMerge
        , testThat "Absent services and cidr-sets are removed with the edges to them" testAbsentDeclarationsArePruned
        , testThat "An undeclared variable is still an error" testUndeclaredVariableStillFails
        ]
    , testGroup
        "Inventory files"
        [ testThat "The walk skips variables.kdl at the root, and each file keeps its path" testWalkSkipsRootDeclarations
        , testThat "The walk parses a variables.kdl in a subdirectory" testWalkParsesNestedVariablesKdl
        , testThat "An inventory file keeps duplicate variables" testInventoryFileKeepsDuplicates
        , testProperty "toInventory keeps the last value of each name" $
            forAll genVarFile propLastValueWins
        ]
    , testGroup
        "Leaves"
        [ testThat "Leaves of the mono layout" testLeavesOfMonoLayout
        , testProperty "The leaves keep the input order" $
            forAll genAttributeFiles (\files -> leafInventories files `List.isSubsequenceOf` files)
        , testProperty "The leaves are the files with a maximal attribute set" $
            forAll genAttributeFiles propLeavesAreMaximal
        , testProperty "There is a leaf when there is a file" $
            forAll genAttributeFiles (\files -> not (null files) ==> not (null (leafInventories files)))
        ]
    ]

testLeavesOfMonoLayout :: TestEff Unit
testLeavesOfMonoLayout = do
  inventoryFiles <- getInventoryFiles declaredFixture
  assertEqual
    "cloud-a/inventory.kdl is not a leaf"
    (map fixturePath ["cloud-a/dev.kdl", "cloud-a/prod.kdl", "cloud-b/prod.kdl"])
    (map (.path) (leafInventories inventoryFiles))

-- | Up to 6 files with random attributes. Duplicate attribute sets occur.
genAttributeFiles :: Gen (List InventoryFile)
genAttributeFiles = do
  count <- choose (0, 6)
  forM [1 .. count] $ \index -> do
    attributes <- genAttributes
    pure InventoryFile {path = display (index :: Int), attributes, varList = []}

-- | The model: keep the distinct attribute sets, largest first, and drop
-- each set that is a submap of a set kept before. A file is a leaf when its
-- set is kept.
propLeavesAreMaximal :: List InventoryFile -> Property
propLeavesAreMaximal files =
  let keep kept attributes
        | any (attributes `Map.isSubmapOf`) kept = kept
        | otherwise = attributes : kept
      maximalSets =
        files
          & map (.attributes)
          & nubOrd
          & List.sortOn (\attributes -> Down (Map.size attributes))
          & foldl' keep []
  in leafInventories files === filter (\file -> file.attributes `elem` maximalSets) files

declaredFixture :: OsPath
declaredFixture = [osp|./test/fixtures/inventory-declared|]

-- | The path of a file of the declared fixture, rendered as in the messages.
fixturePath :: FilePath -> Text
fixturePath name = quote (T.pack ("./test/fixtures/inventory-declared" FilePath.</> name))

testWalkSkipsRootDeclarations :: TestEff Unit
testWalkSkipsRootDeclarations = do
  inventoryFiles <- getInventoryFiles declaredFixture
  assertEqual
    "The four inventory files, sorted, and not variables.kdl"
    (map fixturePath ["cloud-a/dev.kdl", "cloud-a/inventory.kdl", "cloud-a/prod.kdl", "cloud-b/prod.kdl"])
    (map (.path) inventoryFiles)

testWalkParsesNestedVariablesKdl :: TestEff Unit
testWalkParsesNestedVariablesKdl = do
  fixture <- copyFixtureTree "./test/fixtures/inventory-declared"
  let nested = ("cloud-a/variables.kdl", "variables {\n}\n")
  result <- withTempTree (nested : fixture) $ \dir ->
    runCapturingErrors (getInventoryFiles dir & runFileSystem)
  assertErrorCodes [ErrorCode 234] result

testInventoryFileKeepsDuplicates :: TestEff Unit
testInventoryFileKeepsDuplicates = do
  let content =
        """
        inventory cloud="a" {
          var "x" {
            value "first.example.com"
          }
          var "x" {
            value "second.example.com"
          }
        }
        """
  inventoryFiles <- withTempTree [("a.kdl", content)] getInventoryFiles
  inventoryFile <- assertJust "One inventory file" (listToMaybe inventoryFiles)
  assertEqual
    "Both variables are kept, in file order"
    [Just "first.example.com", Just "second.example.com"]
    (map (.value) inventoryFile.varList)

-- | 'InventoryVariable' equality ignores values, so compare the values only
inventoryValues :: AggregatedInventory -> Map VariableName (Maybe Text)
inventoryValues inventory = fmap (.value) inventory.aggregatedVars

testAbsentValuesMerge :: TestEff Unit
testAbsentValuesMerge = do
  prod <- onPremisesInventory "prod"
  assertEqual
    "Prod: absent values are parsed, and an absent value replaces a less specific one"
    ( Map.fromList
        [ ("guardtime-fqdn", Nothing)
        , ("guardtime-cidr", Just "10.110.30.10/32")
        , ("tracing-fqdn", Nothing)
        , ("ntp-cidr", Nothing)
        , ("pg-cidr", Just "10.110.20.0/24")
        , ("pg-integrations-cidr", Nothing)
        ]
    )
    (inventoryValues prod)
  staging <- onPremisesInventory "staging"
  assertEqual
    "Staging: a value replaces a less specific absent value"
    ( Map.fromList
        [ ("guardtime-fqdn", Just "guardtime.staging.example.com")
        , ("tracing-fqdn", Just "tracing.example.com")
        , ("pg-integrations-cidr", Just "10.0.0.0/24")
        ]
    )
    (inventoryValues staging)

testAbsentDeclarationsArePruned :: TestEff Unit
testAbsentDeclarationsArePruned = do
  prod <- onPremisesInventory "prod"
  declarations <- partitionDeclarations <$> assertParseDocument "test/fixtures/absent-and-cidr-routes.kdl"
  resolved <- resolveDeclarations prod declarations.services declarations.cidrs
  assertEqual
    "The tracing service is removed"
    (Set.fromList ["app", "gateway", "guardtime"])
    (Set.fromList (fmap (.serviceName) resolved.services))
  assertEqual
    "The ntp cidr-set is removed, postgresql keeps its present rule only"
    [("postgresql", [Right ("10.110.20.0/24", Just "PostgreSQL")])]
    (fmap (\c -> (c.setName, fmap (.cidr) (NE.toList c.cidrRules))) resolved.cidrs)
  app <- assertJust "app is kept" $ find (\s -> s.serviceName == "app") resolved.services
  assertEqual
    "The depends-on towards tracing is dropped"
    ["guardtime", "gateway"]
    (fmap (.connectionWith) app.serviceConnections)
  assertEqual
    "The connect towards ntp is dropped"
    ["postgresql"]
    (fmap (.connectTarget) app.cidrConnections)
  guardtime <- assertJust "guardtime is kept" $ find (\s -> s.serviceName == "guardtime") resolved.services
  assertEqual
    "guardtime keeps only its cidr"
    (Nothing, [Right ("10.110.30.10/32", Just "Guardtime LB")])
    (guardtime.serviceInfo.serviceFqdn, guardtime.serviceInfo.serviceCidrs)
  assertEqual
    "Each removal is reported"
    [ "Service tracing is not deployed here: all its fqdn and cidr variables are #null."
    , "cidr-set ntp is not deployed here: all its cidr variables are #null."
    , "Dropping depends-on tracing from service app."
    , "Dropping connect ntp from service app."
    ]
    resolved.warnings

testUndeclaredVariableStillFails :: TestEff Unit
testUndeclaredVariableStillFails = do
  declarations <- partitionDeclarations <$> assertParseDocument "test/fixtures/absent-and-cidr-routes.kdl"
  result <- runCapturingErrors (resolveDeclarations (AggregatedInventory mempty mempty) declarations.services declarations.cidrs)
  errors <- assertLeft "Resolution with an empty inventory should fail" result
  assertEqual
    "The first undeclared variable is reported"
    (NE.singleton (variableNotFound "guardtime-fqdn"))
    errors

testCollectingInventoriesFromFileSystem :: TestEff Unit
testCollectingInventoriesFromFileSystem = do
  inventories <-
    listInventoryFiles [osp|./test/fixtures/inventory|]
      >>= traverse OsPath.decodeUtf
  assertEqual
    "Inventories"
    (Set.fromList ["./test/fixtures/inventory/aws/staging/inventory.kdl", "./test/fixtures/inventory/aws/prod/inventory.kdl", "./test/fixtures/inventory/aws/dev/inventory.kdl", "./test/fixtures/inventory/aws/inventory.kdl"])
    (Set.fromList inventories)

testResolvingVariableFromInventory :: HasCallStack => TestEff Unit
testResolvingVariableFromInventory = do
  let opensearchFqdn =
        InventoryVariable
          { name = "opensearch-fqdn"
          , value = Just "opensearch.aws.2423423f.internal.network"
          , description = Just "OpenSearch in use in our AWS environment for dev specifically"
          }
  let aggregatedInventory =
        AggregatedInventory
          { aggregatedAttributes = Map.fromList [("cloud", "aws"), ("env", "dev")]
          , aggregatedVars = Map.fromList [("opensearch-fqdn", opensearchFqdn)]
          }

  service <- assertParse (KDL.document serviceDecoder) "test/fixtures/service-with-var.kdl"
  assertEqual
    "OpenSearch FQDN is not yet resolved"
    (Just (Left (Var "opensearch-fqdn")))
    service.serviceInfo.serviceFqdn

  resolvedService <- assertJust "Service is present" =<< resolveServiceVars aggregatedInventory service
  assertEqual
    "OpenSearch FQDN is resolved"
    (Just (Right "opensearch.aws.2423423f.internal.network"))
    resolvedService.serviceInfo.serviceFqdn

testInventoryMergeFromFileSystem :: TestEff Unit
testInventoryMergeFromFileSystem = do
  inventories <- getInventories [osp|./test/fixtures/inventory|]
  let aggregatedInventory = mergeInventories (Selector (Just "aws")) (Selector Nothing) (Selector (Just "dev")) inventories

  assertEqual
    "Inventories are aggregated correctly"
    AggregatedInventory {aggregatedAttributes = Map.fromList [("cloud", "aws"), ("env", "dev")], aggregatedVars = Map.fromList [("my-var", InventoryVariable {name = "my-var", value = Just "aws-base-inventory", description = Just "Base value for the AWS environment"})]}
    aggregatedInventory

  let service = emptyService {serviceName = "app", serviceInfo = ServiceInfo {serviceFqdn = Just (Left (Var "my-var")), serviceCidrs = [], serviceContext = Nothing, servicePorts = Set.fromList [], rendererProps = Map.empty}}

  resolvedService <- assertJust "Service is present" =<< resolveServiceVars aggregatedInventory service

  assertEqual
    "Variable resolved through filesystem inventories"
    (Just (Right "aws-dev-value"))
    resolvedService.serviceInfo.serviceFqdn

-- * Merge properties

-- | The cloud, region and environment selectors.
type Selectors = Tuple3 (Maybe Text) (Maybe Text) (Maybe Text)

-- | Selectors, and up to 8 inventories with random attributes and variables.
genMergeCase :: Gen (Tuple2 Selectors (List Inventory))
genMergeCase = do
  -- Selectors are mostly set, and there are many inventories, so that
  -- several inventories match and ties on a name occur.
  selectors <-
    (,,)
      <$> frequency [(1, pure Nothing), (4, elements [Just "a", Just "b"])]
      <*> frequency [(1, pure Nothing), (2, pure (Just "r"))]
      <*> frequency [(1, pure Nothing), (4, elements [Just "prod", Just "dev"])]
  count <- choose (0, 8)
  inventories <- vectorOf count (Inventory <$> genAttributes <*> (variablesByName <$> smallListOf genInventoryVariable))
  pure (selectors, inventories)
  where
    variablesByName variables = Map.fromList (map (\variable -> (variable.name, variable)) variables)

mergeWith :: Selectors -> List Inventory -> AggregatedInventory
mergeWith (cloud, region, env) = mergeInventories (Selector cloud) (Selector region) (Selector env)

selectorMap :: Selectors -> Map Text Text
selectorMap (cloud, region, env) =
  Map.fromList (catMaybes [("cloud",) <$> cloud, ("region",) <$> region, ("env",) <$> env])

-- | 'InventoryVariable' equality compares the names only.
valueAndDescription :: InventoryVariable -> Tuple2 (Maybe Text) (Maybe Text)
valueAndDescription variable = (variable.value, variable.description)

-- | The model: for each name, among the inventories that match the selector
-- and have the name, take the one with the most attributes. On a tie, the
-- first one in the input wins.
propMostSpecificWins :: Tuple2 Selectors (List Inventory) -> Property
propMostSpecificWins (selectors, inventories) =
  let matching = filter (\inventory -> inventory.attributes `Map.isSubmapOf` selectorMap selectors) inventories
      names = nubOrd (concatMap (Map.keys . (.vars)) matching)
      winner name =
        let candidates = filter (Map.member name . (.vars)) matching
            mostAttributes = maximum (map (Map.size . (.attributes)) candidates)
        in find (\inventory -> Map.size inventory.attributes == mostAttributes) candidates
             >>= (Map.lookup name . (.vars))
      expected = Map.fromList (mapMaybe (\name -> (name,) . valueAndDescription <$> winner name) names)
      -- Two matching inventories with the most attributes both give the name.
      isTie name =
        let sizes = map (Map.size . (.attributes)) (filter (Map.member name . (.vars)) matching)
        in length (filter (== maximum sizes) sizes) >= 2
  in cover 5 (any isTie names) "a tie on a name" $
       fmap valueAndDescription (mergeWith selectors inventories).aggregatedVars === expected

genVarFile :: Gen InventoryFile
genVarFile = InventoryFile "a.kdl" <$> genAttributes <*> smallListOf genInventoryVariable

-- | The model: the last variable of each name in the file order.
propLastValueWins :: InventoryFile -> Property
propLastValueWins inventoryFile =
  let lastOf name = List.find (\variable -> variable.name == name) (reverse inventoryFile.varList)
      names = nubOrd (map (.name) inventoryFile.varList)
      expected = Map.fromList (mapMaybe (\name -> (name,) . valueAndDescription <$> lastOf name) names)
  in fmap valueAndDescription (toInventory inventoryFile).vars === expected
