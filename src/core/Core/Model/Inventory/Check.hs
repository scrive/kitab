-- | Check the inventories against the variable declarations of
-- @variables.kdl@, and the use sites in the definition files.
--
-- The checks are numbered as in the design
-- (@doc/specs/2026-11-30-inventory-variable-declarations-design.md@).
module Core.Model.Inventory.Check
  ( VarUse (..)
  , UseSite (..)
  , varUses
  , DeclarationError (..)
  , checkDeclarations
  , withDeclaredDescriptions
  ) where

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Core.Model.CIDRSet
import Core.Model.Inventory
import Core.Model.Inventory.Aggregated (leafInventories, mergeForAttributes)
import Core.Model.InventoryVariable
import Core.Model.Service
import Core.Model.VariableDeclaration
import Core.Model.VariableType
import Core.Variable

-- | A @(var)@ reference in a definition file, with the type that its place
-- needs.
data VarUse = VarUse
  { variable :: VariableName
  , expected :: TypeName
  , usedIn :: UseSite
  }
  deriving stock (Eq, Show)

-- | The declaration that holds a @(var)@ reference.
data UseSite
  = InService Text
  | InCidrSet Text
  deriving stock (Eq, Ord, Show)

-- | The fqdn of a service needs an @fqdn@ variable. The cidrs of a service,
-- and the cidr and excepts of a cidr-rule, need a @cidr@ variable.
varUses :: List (Service Var) -> List (CIDRSet Var) -> List VarUse
varUses services cidrSets =
  concatMap serviceUses services <> concatMap cidrSetUses cidrSets
  where
    serviceUses service =
      let usedIn = InService (display service.serviceName)
          fqdnUses = maybe [] (entryUses fqdnTypeName usedIn) service.serviceInfo.serviceFqdn
          cidrUses = concatMap (entryUses cidrTypeName usedIn) service.serviceInfo.serviceCidrs
      in fqdnUses <> cidrUses
    cidrSetUses cidrSet =
      cidrSet.cidrRules
        & NE.toList
        & concatMap (\rule -> rule.cidr : rule.excepts)
        & concatMap (entryUses cidrTypeName (InCidrSet cidrSet.setName))
    entryUses :: TypeName -> UseSite -> Either Var a -> List VarUse
    entryUses expected usedIn = \case
      Left (Var variable) -> [VarUse {variable, expected, usedIn}]
      Right _ -> []

data DeclarationError
  = -- | Check 1
    DuplicateDeclaration VariableName
  | -- | Check 2
    UnknownType VariableName TypeName
  | -- | Check 3: path, variable
    UndeclaredInInventory Text VariableName
  | -- | Check 4: path, variable, value, type, reason
    InvalidValue Text VariableName Text TypeName Text
  | -- | Check 5: path, variable
    NullOnRequired Text VariableName
  | -- | Check 9: path, variable
    DuplicateInInventory Text VariableName
  | -- | Check 10: first path, second path, attributes
    SameAttributes Text Text (Map Text Text)
  | -- | Check 6: leaf path, variable
    MissingInLeaf Text VariableName
  | -- | Check 7: service or cidr-set, variable
    UndeclaredReference UseSite VariableName
  | -- | Check 8: service or cidr-set, variable, expected type, declared type
    TypeMismatch UseSite VariableName TypeName TypeName
  deriving stock (Eq, Ord, Show)

-- | All the errors, in the order of the checks 1, 2, 3, 4, 5, 9, 10, 6, 7, 8.
-- An empty list means that all is good.
--
-- When a variable is declared more than once, the other checks use the
-- first declaration.
checkDeclarations
  :: List VariableDeclaration
  -> List InventoryFile
  -> List VarUse
  -> List DeclarationError
checkDeclarations declarations inventoryFiles uses =
  nubOrd $
    duplicateDeclarations
      <> unknownTypes
      <> concatMap undeclaredInInventory inventoryFiles
      <> concatMap invalidValues inventoryFiles
      <> concatMap nullOnRequired inventoryFiles
      <> concatMap duplicateInInventory inventoryFiles
      <> sameAttributes
      <> concatMap missingInLeaf (nubOrdOn (.attributes) (leafInventories inventoryFiles))
      <> undeclaredReferences
      <> typeMismatches
  where
    uniqueDeclarations = nubOrdOn (.name) declarations
    declarationsByName =
      uniqueDeclarations
        <&> (\declaration -> (declaration.name, declaration))
        & Map.fromList
    lookupDeclaration variable = Map.lookup variable declarationsByName

    -- Check 1
    duplicateDeclarations =
      declarations
        & map (.name)
        & duplicatesOf
        & map DuplicateDeclaration

    -- Check 2
    unknownTypes =
      uniqueDeclarations
        & filter (\declaration -> Map.notMember declaration.typeName builtinTypes)
        & map (\declaration -> UnknownType declaration.name declaration.typeName)

    -- Check 3
    undeclaredInInventory inventoryFile =
      inventoryFile.varList
        & filter (\var -> isNothing (lookupDeclaration var.name))
        & map (\var -> UndeclaredInInventory inventoryFile.path var.name)

    -- Check 4. A #null value and a variable with an unknown type are not
    -- checked here.
    invalidValues inventoryFile =
      mapMaybe (invalidValue inventoryFile.path) inventoryFile.varList
    invalidValue path var = do
      value <- var.value
      declaration <- lookupDeclaration var.name
      variableType <- Map.lookup declaration.typeName builtinTypes
      case variableType.validate value of
        Left reason -> Just (InvalidValue path var.name value declaration.typeName reason)
        Right () -> Nothing

    -- Check 5
    nullOnRequired inventoryFile =
      inventoryFile.varList
        & filter (\var -> isNothing var.value && maybe False (\declaration -> not declaration.optional) (lookupDeclaration var.name))
        & map (\var -> NullOnRequired inventoryFile.path var.name)

    -- Check 9
    duplicateInInventory inventoryFile =
      inventoryFile.varList
        & map (.name)
        & duplicatesOf
        & map (DuplicateInInventory inventoryFile.path)

    -- Check 10. Each file is reported with the first earlier file that has
    -- the same attributes.
    sameAttributes =
      inventoryFiles
        & zipWith (\earlier inventoryFile -> (earlier, inventoryFile)) (List.inits inventoryFiles)
        & mapMaybe
          ( \(earlier, inventoryFile) ->
              find (\other -> other.attributes == inventoryFile.attributes) earlier
                <&> (\other -> SameAttributes other.path inventoryFile.path inventoryFile.attributes)
          )

    -- Check 6. An optional variable needs a value too: #null. Of the leaves
    -- with the same attributes, only the first one is checked: check 10
    -- already reports the others, and they merge to the same result.
    inventories = map toInventory inventoryFiles
    missingInLeaf leaf =
      let merged = mergeForAttributes leaf.attributes inventories
      in uniqueDeclarations
           & filter (\declaration -> Map.notMember declaration.name merged)
           & map (\declaration -> MissingInLeaf leaf.path declaration.name)

    -- Check 7
    undeclaredReferences =
      uses
        & filter (\use -> isNothing (lookupDeclaration use.variable))
        & map (\use -> UndeclaredReference use.usedIn use.variable)

    -- Check 8. An undeclared variable is reported by check 7 only, and a
    -- variable with an unknown type by check 2 only.
    typeMismatches =
      mapMaybe typeMismatch uses
    typeMismatch use = do
      declaration <- lookupDeclaration use.variable
      guard (Map.member declaration.typeName builtinTypes)
      if declaration.typeName == use.expected
        then Nothing
        else Just (TypeMismatch use.usedIn use.variable use.expected declaration.typeName)

-- | The names that occur more than once, each one time, in order of first
-- occurrence.
duplicatesOf :: Ord a => List a -> List a
duplicatesOf names =
  let counts = Map.fromListWith (+) (map (\name -> (name, 1 :: Int)) names)
  in names
       & filter (\name -> Map.findWithDefault 0 name counts > 1)
       & nubOrd

-- | Give each value that has no description the description of its
-- declaration. A value description wins.
withDeclaredDescriptions :: List VariableDeclaration -> Inventory -> Inventory
withDeclaredDescriptions declarations inventory =
  Inventory
    { attributes = inventory.attributes
    , vars = fmap withDescription inventory.vars
    }
  where
    declaredDescriptions =
      declarations
        & nubOrdOn (.name)
        <&> (\declaration -> (declaration.name, declaration.description))
        & Map.fromList
    withDescription var =
      InventoryVariable
        { name = var.name
        , value = var.value
        , description = var.description <|> Map.lookup var.name declaredDescriptions
        }
