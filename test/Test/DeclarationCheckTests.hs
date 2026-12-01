{-# LANGUAGE QuasiQuotes #-}

module Test.DeclarationCheckTests (test) where

import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import KDL qualified
import System.OsPath (osp)
import Test.Tasty
import Test.Tasty.QuickCheck

import Core.Model.CIDRSet
import Core.Model.Inventory
import Core.Model.Inventory.Aggregated (leafInventories)
import Core.Model.Inventory.Check
import Core.Model.InventoryVariable
import Core.Model.Service
import Core.Model.VariableDeclaration
import Core.Model.VariableType
import Core.Variable
import Driver.Inventory (getInventoryFiles)
import Parser.V1.VariableDeclaration (variablesDecoder)
import Test.Utils

test :: TestTree
test =
  testGroup
    "Declaration checks"
    [ testThat "The declared fixture is clean" testFixtureIsClean
    , testProperty "A consistent world has no error" $
        forAll genCleanWorld (\(declarations, inventoryFiles, uses) -> checkDeclarations declarations inventoryFiles uses === [])
    , testProperty "No error is reported two times" $
        forAll genWorld (\(declarations, inventoryFiles, uses) -> isDistinct (checkDeclarations declarations inventoryFiles uses))
    , testProperty "The errors come in the order of the checks" $
        forAll genWorld (\(declarations, inventoryFiles, uses) -> isOrderedByCheck (checkDeclarations declarations inventoryFiles uses))
    , testThat "The errors come in the order of the checks: one error of each" testErrorOrder
    , testProperty "Check 4: a value is reported exactly when its type rejects it" $
        checkCoverage (forAll genWorld propInvalidValues)
    , testThat "Check 5 uses the first declaration of a variable" testNullUsesFirstDeclaration
    , testProperty "Check 6: each distinct leaf reports the declared names that it and its parents do not give" $
        forAll genWorld propMissingPerLeaf
    , testThat "Check 6 examines each leaf" testMissingInEachLeaf
    , testThat "Check 10 pairs each file with the first earlier file" testSameAttributesThreeFiles
    , testProperty "Checks 5 and 6: an optional variable can be #null, but not missing" $
        forAll genWorld propMissingIsNotAbsent
    , testThat "Check 6 reports a missing value once for leaves with the same attributes" $
        assertEqual
          "One KITAB-716 and one missing value"
          [SameAttributes "a.kdl" "b.kdl" cloudA, MissingInLeaf "a.kdl" "x"]
          (checkDeclarations [declaration "x"] [leaf [], mkInventoryFile "b.kdl" [("cloud", "a")] []] [])
    , testProperty "Check 8: a use is reported exactly when its built-in type differs" $
        checkCoverage (forAll genWorld propTypeMismatches)
    , testThat "varUses finds each variable of a service and of a cidr-set" testVarUses
    , testThat "Check 8: type mismatch on a cidr-rule except" $
        assertEqual
          "x is fqdn, used in an except"
          [TypeMismatch (InCidrSet "db") "x" "cidr" "fqdn"]
          (checkDeclarations [declaration "x", cidrDeclaration "db-cidr"] [] (varUses [] [cidrSetExcepting "x"]))
    , testGroup
        "Declared descriptions"
        [ testProperty "Names and values do not change" . forAll genDescriptionCase $
            ( \(declarations, inventory) ->
                let result = withDeclaredDescriptions declarations inventory
                in fmap (.value) result.vars === fmap (.value) inventory.vars .&&. result.attributes === inventory.attributes
            )
        , testProperty "A value description wins, else the first declaration gives it" $
            forAll genDescriptionCase propDescriptionFallback
        ]
    ]

declarationOf :: TypeName -> VariableName -> VariableDeclaration
declarationOf typeName name =
  VariableDeclaration {name, typeName, optional = False, description = "Declared " <> display name}

declaration :: VariableName -> VariableDeclaration
declaration = declarationOf "fqdn"

cidrDeclaration :: VariableName -> VariableDeclaration
cidrDeclaration = declarationOf "cidr"

portDeclaration :: VariableName -> VariableDeclaration
portDeclaration = declarationOf "port"

var :: VariableName -> Maybe Text -> InventoryVariable
var name value = InventoryVariable {name, value, description = Nothing}

cloudA :: Map Text Text
cloudA = Map.fromList [("cloud", "a")]

-- | One file with cloud=a, so that it is a leaf.
leaf :: List InventoryVariable -> InventoryFile
leaf = mkInventoryFile "a.kdl" [("cloud", "a")]

-- | The uses of a service "svc" with the given fqdn and cidr variables.
serviceUses :: Maybe VariableName -> List VariableName -> List VarUse
serviceUses fqdn cidrs =
  varUses
    [ emptyService
        { serviceName = "svc"
        , serviceInfo =
            emptyServiceInfo
              { serviceFqdn = fmap (Left . Var) fqdn
              , serviceCidrs = map (Left . Var) cidrs
              }
        }
    ]
    []

-- | A cidr-set "db" on db-cidr, with the given variable as an except.
cidrSetExcepting :: VariableName -> CIDRSet Var
cidrSetExcepting variable =
  CIDRSet
    { setName = "db"
    , cidrRules = NE.singleton CidrRuleNode {cidr = Left (Var "db-cidr"), excepts = [Left (Var variable)]}
    , ports = []
    , context = Nothing
    , rendererProps = Map.empty
    }

testFixtureIsClean :: TestEff Unit
testFixtureIsClean = do
  declarations <- assertParse (KDL.document variablesDecoder) "test/fixtures/inventory-declared/variables.kdl"
  inventoryFiles <- getInventoryFiles [osp|./test/fixtures/inventory-declared|]
  assertEqual "No error" [] (checkDeclarations declarations inventoryFiles (serviceUses (Just "cache-fqdn") ["db-cidr"]))

-- | One error of each check, in the order of the checks. This is also the
-- single-error test of the checks 1, 2, 3, 5, 6, 7, 8 (service cidr), 9 and 10.
testErrorOrder :: TestEff Unit
testErrorOrder = do
  let declarations =
        [ declaration "fqdn-var"
        , portDeclaration "port-var"
        , declaration "fqdn-var"
        , declaration "missing"
        ]
  let inventoryFiles =
        [ leaf
            [ var "fqdn-var" (Just "a.example.com")
            , var "fqdn-var" Nothing
            , var "fqdn-var" (Just "10.0.0.0/24")
            , var "undeclared" (Just "u.example.com")
            , var "undeclared-null" Nothing
            , var "port-var" (Just "80")
            ]
        , mkInventoryFile "b.kdl" [("cloud", "a")] []
        ]
  let reason = either identity (const "") (fqdnType.validate "10.0.0.0/24")
  assertEqual
    "Checks 1, 2, 3, 4, 5, 9, 10, 6, 7, 8"
    [ DuplicateDeclaration "fqdn-var"
    , UnknownType "port-var" "port"
    , UndeclaredInInventory "a.kdl" "undeclared"
    , UndeclaredInInventory "a.kdl" "undeclared-null"
    , InvalidValue "a.kdl" "fqdn-var" "10.0.0.0/24" "fqdn" reason
    , NullOnRequired "a.kdl" "fqdn-var"
    , DuplicateInInventory "a.kdl" "fqdn-var"
    , SameAttributes "a.kdl" "b.kdl" cloudA
    , MissingInLeaf "a.kdl" "missing"
    , UndeclaredReference (InService "svc") "unknown-ref"
    , TypeMismatch (InService "svc") "fqdn-var" "cidr" "fqdn"
    ]
    (checkDeclarations declarations inventoryFiles (serviceUses (Just "unknown-ref") ["fqdn-var"]))

-- | Two sibling leaves under one parent. Each leaf misses a different
-- variable, so both must be examined.
testMissingInEachLeaf :: TestEff Unit
testMissingInEachLeaf =
  assertEqual
    "prod misses y, dev misses x"
    [MissingInLeaf "prod.kdl" "y", MissingInLeaf "dev.kdl" "x"]
    ( checkDeclarations
        [declaration "x", declaration "y"]
        [ leaf []
        , mkInventoryFile "prod.kdl" [("cloud", "a"), ("env", "prod")] [var "x" (Just "x.example.com")]
        , mkInventoryFile "dev.kdl" [("cloud", "a"), ("env", "dev")] [var "y" (Just "y.example.com")]
        ]
        []
    )

testSameAttributesThreeFiles :: TestEff Unit
testSameAttributesThreeFiles =
  assertEqual
    "b and c are each paired with a"
    [SameAttributes "a.kdl" "b.kdl" cloudA, SameAttributes "a.kdl" "c.kdl" cloudA]
    ( checkDeclarations
        []
        [leaf [], mkInventoryFile "b.kdl" [("cloud", "a")] [], mkInventoryFile "c.kdl" [("cloud", "a")] []]
        []
    )

testNullUsesFirstDeclaration :: TestEff Unit
testNullUsesFirstDeclaration = do
  let required = declaration "x"
  let optionalOne = required {optional = True}
  assertEqual
    "The first declaration is required"
    [DuplicateDeclaration "x", NullOnRequired "a.kdl" "x"]
    (checkDeclarations [required, optionalOne] [leaf [var "x" Nothing]] [])
  assertEqual
    "The first declaration is optional"
    [DuplicateDeclaration "x"]
    (checkDeclarations [optionalOne, required] [leaf [var "x" Nothing]] [])

-- * Generators

genDeclaration :: Gen VariableDeclaration
genDeclaration = do
  name <- elements variableNames
  typeName <- elements ["fqdn", "cidr", "port"]
  isOptional <- arbitrary
  description <- elements ["Declared one", "Declared two"]
  pure VariableDeclaration {name, typeName, optional = isOptional, description}

genInventoryFiles :: Gen (List InventoryFile)
genInventoryFiles = do
  count <- choose (0, 4)
  forM [1 .. count] $ \index ->
    InventoryFile (display (index :: Int) <> ".kdl") <$> genAttributes <*> smallListOf genInventoryVariable

genUse :: Gen VarUse
genUse = VarUse <$> elements variableNames <*> elements [fqdnTypeName, cidrTypeName] <*> elements [InService "svc", InCidrSet "db"]

-- | Random declarations, inventory files and uses, with many errors.
genWorld :: Gen (Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse))
genWorld = (,,) <$> smallListOf genDeclaration <*> genInventoryFiles <*> smallListOf genUse

-- | Unique declarations with built-in types, a valid value (or #null when
-- optional) for each one in the parent or in the leaf, and uses that match
-- the types. Sometimes there is no inventory file, or only the parent.
genCleanWorld :: Gen (Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse))
genCleanWorld = do
  names <- sublistOf variableNames
  declarations <- forM names $ \name ->
    VariableDeclaration name <$> elements [fqdnTypeName, cidrTypeName] <*> arbitrary <*> pure "Declared"
  let validValue decl
        | decl.typeName == fqdnTypeName = "a.example.com"
        | otherwise = "10.0.0.0/24"
  placed <- forM declarations $ \decl -> do
    value <- if decl.optional then elements [Nothing, Just (validValue decl)] else pure (Just (validValue decl))
    inParent <- arbitrary
    pure (inParent, InventoryVariable {name = decl.name, value, description = Nothing})
  let parentVars = map snd (filter fst placed)
  let leafVars = map snd (filter (not . fst) placed)
  layout <- elements [0, 1, 2 :: Int]
  let inventoryFiles = case layout of
        0 -> []
        1 -> [mkInventoryFile "parent.kdl" [("cloud", "a")] (map snd placed)]
        _ ->
          [ mkInventoryFile "parent.kdl" [("cloud", "a")] parentVars
          , mkInventoryFile "leaf.kdl" [("cloud", "a"), ("env", "prod")] leafVars
          ]
  uses <- forM declarations $ \decl ->
    VarUse decl.name decl.typeName <$> elements [InService "svc", InCidrSet "db"]
  pure (declarations, inventoryFiles, uses)

genDescriptionCase :: Gen (Tuple2 (List VariableDeclaration) Inventory)
genDescriptionCase = do
  declarations <- smallListOf genDeclaration
  vars <- smallListOf genInventoryVariable
  attributes <- genAttributes
  pure (declarations, Inventory {attributes, vars = Map.fromList (map (\inventoryVar -> (inventoryVar.name, inventoryVar)) vars)})

-- * Models and properties

-- | The decl that the checks use: the first one with the name.
firstDeclaration :: List VariableDeclaration -> VariableName -> Maybe VariableDeclaration
firstDeclaration declarations name = find (\decl -> decl.name == name) declarations

isBuiltin :: TypeName -> Bool
isBuiltin typeName = Map.member typeName builtinTypes

isDistinct :: List DeclarationError -> Property
isDistinct errors = counterexample (show errors) (nubOrd errors == errors)

-- | The position of each check in the output: 1, 2, 3, 4, 5, 9, 10, 6, 7, 8.
checkRank :: DeclarationError -> Int
checkRank = \case
  DuplicateDeclaration {} -> 0
  UnknownType {} -> 1
  UndeclaredInInventory {} -> 2
  InvalidValue {} -> 3
  NullOnRequired {} -> 4
  DuplicateInInventory {} -> 5
  SameAttributes {} -> 6
  MissingInLeaf {} -> 7
  UndeclaredReference {} -> 8
  TypeMismatch {} -> 9

isOrderedByCheck :: List DeclarationError -> Property
isOrderedByCheck errors =
  let ranks = map checkRank errors
  in counterexample (show errors) (and (zipWith (<=) ranks (drop 1 ranks)))

propInvalidValues :: Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse) -> Property
propInvalidValues (declarations, inventoryFiles, uses) =
  let errors = checkDeclarations declarations inventoryFiles uses
      -- With a type, the error must also give the declared type.
      isReported path inventoryVar value typeName = any (isInvalidValueOf path inventoryVar.name value typeName) errors
      expectation inventoryFile inventoryVar = case (inventoryVar.value, firstDeclaration declarations inventoryVar.name) of
        (Just value, Just decl)
          | Just variableType <- Map.lookup decl.typeName builtinTypes ->
              isReported inventoryFile.path inventoryVar value (Just decl.typeName) === isLeft (variableType.validate value)
        (Just value, _) -> isReported inventoryFile.path inventoryVar value Nothing === False
        (Nothing, _) -> property True
      anyInvalid = any isAnyInvalidValue errors
  in (cover 20 anyInvalid "some value is invalid" . counterexample (show errors) $ conjoin (concatMap (\inventoryFile -> map (expectation inventoryFile) inventoryFile.varList) inventoryFiles))
  where
    isInvalidValueOf path name value typeName = \case
      InvalidValue errorPath errorName errorValue errorType _ ->
        (errorPath, errorName, errorValue) == (path, name, value) && maybe True (== errorType) typeName
      _ -> False
    isAnyInvalidValue = \case
      InvalidValue {} -> True
      _ -> False

-- | When all the variables are optional, no #null is an error, and each
-- missing value is still an error.
propMissingIsNotAbsent :: Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse) -> Property
propMissingIsNotAbsent (declarations, inventoryFiles, uses) =
  let allOptional = map (\decl -> decl {optional = True}) declarations
      errors = checkDeclarations declarations inventoryFiles uses
      optionalErrors = checkDeclarations allOptional inventoryFiles uses
      isMissing = \case
        MissingInLeaf {} -> True
        _ -> False
      isNullOnRequired = \case
        NullOnRequired {} -> True
        _ -> False
  in filter isMissing optionalErrors === filter isMissing errors
       .&&. filter isNullOnRequired optionalErrors === []

propTypeMismatches :: Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse) -> Property
propTypeMismatches (declarations, inventoryFiles, uses) =
  let errors = checkDeclarations declarations inventoryFiles uses
      expectation use = case firstDeclaration declarations use.variable of
        Just decl ->
          (TypeMismatch use.usedIn use.variable use.expected decl.typeName `elem` errors)
            === (isBuiltin decl.typeName && decl.typeName /= use.expected)
        Nothing -> property (not (any (isMismatchOf use.variable) errors))
  in cover 20 (any (isMismatchOf' errors) uses) "some use is a type mismatch" $
       counterexample (show errors) (conjoin (map expectation uses))
  where
    isMismatchOf' errors use = any (isMismatchOf use.variable) errors
    isMismatchOf name = \case
      TypeMismatch _ errorName _ _ -> errorName == name
      _ -> False

descriptions :: Inventory -> Map VariableName (Maybe Text)
descriptions inventory = fmap (.description) inventory.vars

propDescriptionFallback :: Tuple2 (List VariableDeclaration) Inventory -> Property
propDescriptionFallback (declarations, inventory) =
  let expected inventoryVar = inventoryVar.description <|> fmap (.description) (firstDeclaration declarations inventoryVar.name)
  in descriptions (withDeclaredDescriptions declarations inventory) === fmap expected inventory.vars

-- | The model: for each leaf (the first file of each attribute set), the
-- declared names that no file with a subset of its attributes gives, in
-- declaration order.
propMissingPerLeaf :: Tuple3 (List VariableDeclaration) (List InventoryFile) (List VarUse) -> Property
propMissingPerLeaf (declarations, inventoryFiles, uses) =
  let errors = checkDeclarations declarations inventoryFiles uses
      declaredNames = nubOrd (map (.name) declarations)
      givenFor attributes =
        inventoryFiles
          & filter (\inventoryFile -> inventoryFile.attributes `Map.isSubmapOf` attributes)
          & concatMap (\inventoryFile -> map (.name) inventoryFile.varList)
      missingIn leafFile =
        declaredNames
          & filter (`notElem` givenFor leafFile.attributes)
          & map (MissingInLeaf leafFile.path)
      leaves = List.nubBy (\a b -> a.attributes == b.attributes) (leafInventories inventoryFiles)
      expected = concatMap missingIn leaves
      leavesWithMissing = filter (\leafFile -> not (null (missingIn leafFile))) leaves
      isMissing = \case
        MissingInLeaf {} -> True
        _ -> False
  in cover 10 (length leavesWithMissing >= 2) "two leaves miss a value" $
       filter isMissing errors === expected

-- | Each place that can hold a variable has one, next to a literal.
testVarUses :: TestEff Unit
testVarUses = do
  let service =
        emptyService
          { serviceName = "svc"
          , serviceInfo =
              emptyServiceInfo
                { serviceFqdn = Just (Left (Var "service-fqdn"))
                , serviceCidrs = [Left (Var "service-cidr-1"), Right ("10.0.0.0/8", Nothing), Left (Var "service-cidr-2")]
                }
          }
  let cidrSet =
        CIDRSet
          { setName = "db"
          , cidrRules =
              NE.fromList
                [ CidrRuleNode {cidr = Left (Var "rule-cidr"), excepts = [Left (Var "except-1"), Right ("10.0.0.1/32", Nothing)]}
                , CidrRuleNode {cidr = Right ("10.1.0.0/16", Nothing), excepts = [Left (Var "except-2")]}
                ]
          , ports = []
          , context = Nothing
          , rendererProps = Map.empty
          }
  assertEqual
    "fqdn for the service fqdn, cidr everywhere else, in order"
    [ VarUse "service-fqdn" "fqdn" (InService "svc")
    , VarUse "service-cidr-1" "cidr" (InService "svc")
    , VarUse "service-cidr-2" "cidr" (InService "svc")
    , VarUse "rule-cidr" "cidr" (InCidrSet "db")
    , VarUse "except-1" "cidr" (InCidrSet "db")
    , VarUse "except-2" "cidr" (InCidrSet "db")
    ]
    (varUses [service] [cidrSet])
