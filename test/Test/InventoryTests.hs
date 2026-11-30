{-# LANGUAGE QuasiQuotes #-}

module Test.InventoryTests where

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.Stack
import KDL qualified
import System.OsPath
import System.OsPath qualified as OsPath
import Test.Tasty

import CLI.Error (variableNotFound)
import Core.Model.CIDRSet
import Core.Model.Inventory
import Core.Model.Inventory.Aggregated
import Core.Model.Inventory.Selector
import Core.Model.InventoryVariable
import Core.Model.Service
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
    [ testThat
        "Inventory merge"
        testInventoryMerge
    , testThat
        "Empty selector matches only attribute-less inventories"
        testEmptySelectorMatchesOnlyEmptyAttributes
    , testThat
        "Inventories not matching the selector are excluded"
        testNonMatchingInventoryExcluded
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
    ]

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

testInventoryMerge :: TestEff Unit
testInventoryMerge = do
  let baseOpenSearchFQDN =
        InventoryVariable
          { name = "opensearch-fqdn"
          , value = Just "opensearch.aws.internal.network"
          , description = Just "OpenSearch in use in our AWS environment"
          }
  let baseRedisFQDN =
        InventoryVariable
          { name = "redis-fqdn"
          , value = Just "redis.aws.com"
          , description = Nothing
          }
  let i1 =
        Inventory
          { attributes = Map.fromList [("cloud", "aws")]
          , vars =
              Map.fromList
                [ ("opensearch-fqdn", baseOpenSearchFQDN)
                , ("redis-fqdn", baseRedisFQDN)
                ]
          }
  let overridenOpenSearchFQDN =
        InventoryVariable
          { name = "opensearch-fqdn"
          , value = Just "opensearch.aws.2423423f.internal.network"
          , description = Just "OpenSearch in use in our AWS environment for dev specifically"
          }
  let i2 =
        Inventory
          { attributes = Map.fromList [("cloud", "aws"), ("env", "dev")]
          , vars = Map.fromList [("opensearch-fqdn", overridenOpenSearchFQDN)]
          }
  let expectedAggregatedInventory =
        AggregatedInventory
          { aggregatedAttributes = Map.fromList [("cloud", "aws"), ("env", "dev")]
          , aggregatedVars = Map.fromList [("opensearch-fqdn", overridenOpenSearchFQDN), ("redis-fqdn", baseRedisFQDN)]
          }
  assertEqual
    "Inventories are merged correctly"
    expectedAggregatedInventory
    (mergeInventories (Selector (Just "aws")) (Selector Nothing) (Selector (Just "dev")) [i1, i2])

testEmptySelectorMatchesOnlyEmptyAttributes :: TestEff Unit
testEmptySelectorMatchesOnlyEmptyAttributes = do
  let scopedVar = InventoryVariable {name = "scoped", value = Just "aws-only", description = Nothing}
  let baseVar = InventoryVariable {name = "base", value = Just "everywhere", description = Nothing}
  let scoped = Inventory {attributes = Map.fromList [("cloud", "aws")], vars = Map.fromList [("scoped", scopedVar)]}
  let base = Inventory {attributes = Map.empty, vars = Map.fromList [("base", baseVar)]}
  assertEqual
    "Only the attribute-less inventory survives an empty selector"
    AggregatedInventory {aggregatedAttributes = Map.empty, aggregatedVars = Map.fromList [("base", baseVar)]}
    (mergeInventories (Selector Nothing) (Selector Nothing) (Selector Nothing) [scoped, base])

testNonMatchingInventoryExcluded :: TestEff Unit
testNonMatchingInventoryExcluded = do
  let awsVar = InventoryVariable {name = "v", value = Just "aws-value", description = Nothing}
  let gcpVar = InventoryVariable {name = "v", value = Just "gcp-value", description = Nothing}
  let aws = Inventory {attributes = Map.fromList [("cloud", "aws")], vars = Map.fromList [("v", awsVar)]}
  let gcp = Inventory {attributes = Map.fromList [("cloud", "gcp")], vars = Map.fromList [("v", gcpVar)]}
  assertEqual
    "A gcp inventory is excluded when selecting aws"
    AggregatedInventory {aggregatedAttributes = Map.fromList [("cloud", "aws")], aggregatedVars = Map.fromList [("v", awsVar)]}
    (mergeInventories (Selector (Just "aws")) (Selector Nothing) (Selector Nothing) [aws, gcp])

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
