{-# LANGUAGE RecordWildCards #-}

-- |
--   CLI Errors are given three-digit codes to help with referencing in search engines (especially tickets) and messaging applications.
--   These numbers are picked at random.
module CLI.Error where

import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error)
import Effectful.Error.Static qualified as Error
import GHC.IO.Encoding.Failure (CodingFailureMode (..))
import GHC.IO.Encoding.UTF16 (mkUTF16le)
import GHC.IO.Encoding.UTF8 (mkUTF8)
import KDL (DecodeError, renderDecodeError)
import System.OsPath
import Validation (Validation (..))

import Core.Model.ContextName
import Core.Model.Inventory.Check (DeclarationError (..), UseSite (..))
import Core.Model.InventoryVariable
import Core.Model.Reference (Reference (..))
import Core.Model.VariableType (builtinTypes)
import Core.Quote (quote)
import Core.Validation
import Render.Cilium.Resolved (ResolutionError (..))
import Render.Puml.C4Container.Types (InvalidPumlPropError (..), PumlError (..), UnknownPumlPropError (..))
import Render.Puml.PumlType (knownPumlProps)

data CLIErrorType
  = ParseError
  | FileDoesNotExist
  | GraphMismatched
  | GraphParallel
  | GraphSelfReferential
  | GraphDuplicate
  | UnknownContextFilter
  | VariableNotFound
  | CiliumMissingService
  | CiliumUnreachableService
  | CiliumMissingCidrSet
  | CiliumMissingEntity
  | PumlInvalidProp
  | PumlUnknownProp
  | InventoryDirectoryMissing
  | DeclarationsFileMissing
  | DeclarationDuplicate
  | DeclarationUnknownType
  | InventoryUndeclaredVariable
  | InventoryInvalidValue
  | InventoryNullOnRequired
  | InventoryMissingInLeaf
  | ReferenceUndeclared
  | ReferenceTypeMismatch
  | InventoryDuplicateVariable
  | InventorySameAttributes
  deriving stock (Eq, Show, Ord, Enum, Bounded)

instance Display CLIErrorType where
  displayBuilder = \case
    ParseError -> "Parse error"
    FileDoesNotExist -> "File does not exist"
    GraphMismatched -> "Graph: mismatched connection types"
    GraphParallel -> "Graph: parallel connections"
    GraphSelfReferential -> "Graph: self-referential connection"
    GraphDuplicate -> "Graph: duplicate declaration"
    UnknownContextFilter -> "Unknown context filter"
    VariableNotFound -> "Variable not found"
    CiliumMissingService -> "Cilium: missing service"
    CiliumUnreachableService -> "Cilium: unreachable service"
    CiliumMissingCidrSet -> "Cilium: missing cidr-set"
    CiliumMissingEntity -> "Cilium: missing entity"
    PumlInvalidProp -> "Puml: invalid prop value"
    PumlUnknownProp -> "Puml: unknown prop"
    InventoryDirectoryMissing -> "Inventory: missing directory"
    DeclarationsFileMissing -> "Declarations: missing variables.kdl"
    DeclarationDuplicate -> "Declarations: duplicate variable"
    DeclarationUnknownType -> "Declarations: unknown type"
    InventoryUndeclaredVariable -> "Inventory: undeclared variable"
    InventoryInvalidValue -> "Inventory: invalid value"
    InventoryNullOnRequired -> "Inventory: #null on a required variable"
    InventoryMissingInLeaf -> "Inventory: missing value"
    ReferenceUndeclared -> "Reference: undeclared variable"
    ReferenceTypeMismatch -> "Reference: type mismatch"
    InventoryDuplicateVariable -> "Inventory: duplicate variable"
    InventorySameAttributes -> "Inventory: same attributes"

-- | Graph and Puml variants share a code per family. KITAB-310 is retired:
-- it used to cover all Cilium errors.
errorCodeFromType :: CLIErrorType -> ErrorCode
errorCodeFromType = \case
  ParseError -> ErrorCode 234
  FileDoesNotExist -> ErrorCode 100
  GraphMismatched -> ErrorCode 241
  GraphParallel -> ErrorCode 241
  GraphSelfReferential -> ErrorCode 241
  GraphDuplicate -> ErrorCode 241
  UnknownContextFilter -> ErrorCode 154
  VariableNotFound -> ErrorCode 523
  CiliumMissingService -> ErrorCode 327
  CiliumUnreachableService -> ErrorCode 368
  CiliumMissingCidrSet -> ErrorCode 381
  CiliumMissingEntity -> ErrorCode 396
  PumlInvalidProp -> ErrorCode 412
  PumlUnknownProp -> ErrorCode 412
  InventoryDirectoryMissing -> ErrorCode 596
  DeclarationsFileMissing -> ErrorCode 607
  DeclarationDuplicate -> ErrorCode 618
  DeclarationUnknownType -> ErrorCode 629
  InventoryUndeclaredVariable -> ErrorCode 641
  InventoryInvalidValue -> ErrorCode 652
  InventoryNullOnRequired -> ErrorCode 664
  InventoryMissingInLeaf -> ErrorCode 675
  ReferenceUndeclared -> ErrorCode 683
  ReferenceTypeMismatch -> ErrorCode 694
  InventoryDuplicateVariable -> ErrorCode 705
  InventorySameAttributes -> ErrorCode 716

newtype ErrorCode = ErrorCode Word
  deriving newtype (Eq, Show, Ord)

instance Display ErrorCode where
  displayBuilder (ErrorCode c) = "[KITAB-" <> displayBuilder c <> "]"

data CLIError = CLIError
  { errorType :: CLIErrorType
  , errorCode :: ErrorCode
  , errorMessage :: Text
  }
  deriving stock (Eq, Ord, Show)

instance Display CLIError where
  displayBuilder CLIError {..} =
    "Error: " <> displayBuilder errorCode <> " " <> displayBuilder errorMessage

-- | Throw accumulated validation errors as 'CLIError's, or return the
-- validated value. Centralises the Failure -> throwError / Success -> pure
-- pattern shared by the render drivers.
throwOnFailure
  :: Error (NonEmpty CLIError) :> es
  => (e -> CLIError)
  -> Validation (NonEmpty e) a
  -> Eff es a
throwOnFailure toError = \case
  Failure errors -> Error.throwError (fmap toError errors)
  Success a -> pure a

-- | Build a 'CLIError', deriving the error code from the error type
mkError :: CLIErrorType -> Text -> CLIError
mkError errorType errorMessage =
  CLIError {errorType, errorCode = errorCodeFromType errorType, errorMessage}

noFileAtProvidedLocation :: OsPath -> CLIError
noFileAtProvidedLocation path = fileNotFoundMessage (renderPath path)

-- | Takes the rendered path, so the error catalogue can pass a placeholder.
fileNotFoundMessage :: Text -> CLIError
fileNotFoundMessage path =
  mkError FileDoesNotExist $
    "Could not find file at " <> path <> "."

kdlParseError :: OsPath -> DecodeError -> CLIError
kdlParseError path decodeError = parseErrorMessage (renderPath path) (renderDecodeError decodeError)

-- | Takes the rendered path and decode error, so the error catalogue can pass placeholders.
parseErrorMessage :: Text -> Text -> CLIError
parseErrorMessage path decodeError =
  mkError ParseError $
    "Could not parse file " <> path <> ". Got the following error: " <> decodeError

graphValidationError :: ValidationError -> CLIError
graphValidationError = \case
  Mismatched ((source, target, sourceType), (_, _, targetType)) ->
    graphMismatched (display source) (display target) (display sourceType) (display targetType)
  Parallel source target connectionTypes ->
    graphParallel (display source) (display target) (T.intercalate ", " (map display connectionTypes))
  SelfReferential reference -> graphSelfReferential (display reference)
  Duplicate reference -> graphDuplicate (referenceKind reference) (display reference)

-- | Human-readable kind of a declaration, to start a sentence.
referenceKind :: Reference -> Text
referenceKind = \case
  ServiceRef _ -> "Service"
  EntityRef _ -> "Entity"
  ToolRef _ _ -> "Tool"
  CIDRRef _ -> "Cidr-set"

-- | Arguments: first service, second service, connection type from the
-- first to the second, connection type from the second to the first.
graphMismatched :: Text -> Text -> Text -> Text -> CLIError
graphMismatched source target sourceType targetType =
  mkError GraphMismatched $
    source
      <> " connects to "
      <> target
      <> " via "
      <> sourceType
      <> ", but "
      <> target
      <> " connects to "
      <> source
      <> " via "
      <> targetType
      <> ". Both sides must use the same connection type."

-- | Arguments: source, target, comma-separated connection types.
graphParallel :: Text -> Text -> Text -> CLIError
graphParallel source target connectionTypes =
  mkError GraphParallel $
    source <> " declares more than one connection type to " <> target <> ": " <> connectionTypes <> ". Keep only one."

graphSelfReferential :: Text -> CLIError
graphSelfReferential reference =
  mkError GraphSelfReferential $
    reference <> " declares a connection to itself."

-- | Arguments: kind of declaration (see 'referenceKind'), name.
graphDuplicate :: Text -> Text -> CLIError
graphDuplicate kind name =
  mkError GraphDuplicate $
    kind <> " " <> name <> " is declared more than once. The last declaration would replace the others."

unknownContextFilter :: ContextName -> CLIError
unknownContextFilter contextFilter =
  mkError UnknownContextFilter $
    "Could not find context " <> display contextFilter <> " to filter services."

variableNotFound :: VariableName -> CLIError
variableNotFound expectedVariable =
  mkError VariableNotFound $
    "Could not find a definition for " <> display expectedVariable <> " in provided inventories."

pumlValidationError :: PumlError -> CLIError
pumlValidationError = \case
  InvalidPumlProp InvalidPumlPropError {name, propKey, providedValue, supportedValues} ->
    mkError PumlInvalidProp $
      display name
        <> " has unknown value for "
        <> propKey
        <> ": "
        <> providedValue
        <> ". Supported values are "
        <> T.intercalate ", " supportedValues
  UnknownPumlProp UnknownPumlPropError {name, propKey} ->
    mkError PumlUnknownProp $
      display name
        <> " has unknown puml prop: "
        <> propKey
        <> ". Known props are "
        <> T.intercalate ", " (Set.toList knownPumlProps)

resolutionError :: ResolutionError -> CLIError
resolutionError = \case
  MissingService source target ->
    mkError CiliumMissingService $
      "Service " <> display source <> " connects to undeclared service " <> display target <> "."
  UnreachableService source target ->
    mkError CiliumUnreachableService $
      "Service "
        <> display source
        <> " cannot reach service "
        <> display target
        <> ": it has no fqdn and is not in the same context. Cilium needs either a shared context or an fqdn to emit an egress rule. Note that each context is a separate cluster: a parent and a nested sub-context are not the same context, so nesting alone does not make services reachable."
  MissingCidrSet source target ->
    mkError CiliumMissingCidrSet $
      "Service " <> display source <> " connects to undeclared cidr-set " <> target <> "."
  MissingEntity source target ->
    mkError CiliumMissingEntity $
      "Service " <> display source <> " accesses undeclared entity " <> display target <> "."

-- | Takes the rendered path of the missing file.
declarationsFileMissing :: Text -> CLIError
declarationsFileMissing path =
  mkError DeclarationsFileMissing $
    "Could not find the variable declarations file "
      <> path
      <> ". An inventory directory given with -i must have a variables.kdl file at its root."

-- | Takes the rendered path of the directory given with @-i@.
inventoryDirectoryMissing :: Text -> CLIError
inventoryDirectoryMissing path =
  mkError InventoryDirectoryMissing $
    "Could not find the inventory directory " <> path <> "."

-- | Takes the rendered path of @variables.kdl@, for the errors about the
-- declarations themselves.
declarationError :: Text -> DeclarationError -> CLIError
declarationError declarationsPath = \case
  DuplicateDeclaration variable -> declarationDuplicate declarationsPath (display variable)
  UnknownType variable typeName -> declarationUnknownType declarationsPath (display variable) (display typeName)
  UndeclaredInInventory path variable -> inventoryUndeclaredVariable declarationsPath path (display variable)
  InvalidValue path variable value typeName reason ->
    inventoryInvalidValue path (display variable) value (display typeName) reason
  NullOnRequired path variable -> inventoryNullOnRequired declarationsPath path (display variable)
  DuplicateInInventory path variable -> inventoryDuplicateVariable path (display variable)
  SameAttributes firstPath secondPath attributes ->
    inventorySameAttributes firstPath secondPath (renderAttributes attributes)
  MissingInLeaf path variable -> inventoryMissingInLeaf path (display variable)
  UndeclaredReference usedIn variable -> referenceUndeclared declarationsPath (useSiteKind usedIn) (useSiteName usedIn) (display variable)
  TypeMismatch usedIn variable expected declared ->
    referenceTypeMismatch declarationsPath (useSiteKind usedIn) (useSiteName usedIn) (display variable) (display expected) (display declared)

-- | Human-readable kind of a use site, to start a sentence.
useSiteKind :: UseSite -> Text
useSiteKind = \case
  InService _ -> "Service"
  InCidrSet _ -> "Cidr-set"

useSiteName :: UseSite -> Text
useSiteName = \case
  InService name -> name
  InCidrSet name -> name

-- | Rendered as in an inventory file: @cloud="a" env="prod"@.
renderAttributes :: Map Text Text -> Text
renderAttributes attributes =
  attributes
    & Map.toList
    & map (\(key, value) -> key <> "=" <> quote value)
    & T.unwords

-- | Arguments: path of @variables.kdl@, variable.
declarationDuplicate :: Text -> Text -> CLIError
declarationDuplicate path variable =
  mkError DeclarationDuplicate $
    "Variable " <> variable <> " is declared more than once in " <> path <> ". Keep only one declaration."

-- | Arguments: path of @variables.kdl@, variable, type.
declarationUnknownType :: Text -> Text -> Text -> CLIError
declarationUnknownType path variable typeName =
  mkError DeclarationUnknownType $
    "Variable "
      <> variable
      <> " in "
      <> path
      <> " has the unknown type "
      <> typeName
      <> ". Known types are "
      <> knownTypes
      <> "."
  where
    knownTypes = T.intercalate ", " (map display (Map.keys builtinTypes))

-- | Arguments: path of @variables.kdl@, path of the inventory, variable.
inventoryUndeclaredVariable :: Text -> Text -> Text -> CLIError
inventoryUndeclaredVariable declarationsPath path variable =
  mkError InventoryUndeclaredVariable $
    "Inventory " <> path <> " gives a value to variable " <> variable <> ", but " <> declarationsPath <> " does not declare it."

-- | Arguments: path, variable, value, type, reason.
inventoryInvalidValue :: Text -> Text -> Text -> Text -> Text -> CLIError
inventoryInvalidValue path variable value typeName reason =
  mkError InventoryInvalidValue $
    "Inventory "
      <> path
      <> " gives variable "
      <> variable
      <> " the value "
      <> quote value
      <> ", which is not a valid "
      <> typeName
      <> ": "
      <> reason
      <> "."

-- | Arguments: path of @variables.kdl@, path of the inventory, variable.
inventoryNullOnRequired :: Text -> Text -> Text -> CLIError
inventoryNullOnRequired declarationsPath path variable =
  mkError InventoryNullOnRequired $
    "Inventory "
      <> path
      <> " sets variable "
      <> variable
      <> " to #null, but "
      <> declarationsPath
      <> " does not declare it optional. Give a value, or declare the variable with optional #true."

-- | Arguments: path of the leaf inventory, variable.
inventoryMissingInLeaf :: Text -> Text -> CLIError
inventoryMissingInLeaf path variable =
  mkError InventoryMissingInLeaf $
    "Inventory "
      <> path
      <> " and the inventories it extends give no value to variable "
      <> variable
      <> ". Give a value, or #null if the variable is optional."

-- | Arguments: path of @variables.kdl@, kind of declaration (see
-- 'useSiteKind'), name, variable.
referenceUndeclared :: Text -> Text -> Text -> Text -> CLIError
referenceUndeclared declarationsPath kind name variable =
  mkError ReferenceUndeclared $
    kind <> " " <> name <> " refers to variable " <> variable <> ", but " <> declarationsPath <> " does not declare it."

-- | Arguments: path of @variables.kdl@, kind of declaration (see
-- 'useSiteKind'), name, variable, expected type, declared type.
referenceTypeMismatch :: Text -> Text -> Text -> Text -> Text -> Text -> CLIError
referenceTypeMismatch declarationsPath kind name variable expected declared =
  mkError ReferenceTypeMismatch $
    kind
      <> " "
      <> name
      <> " uses variable "
      <> variable
      <> " as "
      <> expected
      <> ", but "
      <> declarationsPath
      <> " declares it with type "
      <> declared
      <> "."

-- | Arguments: path, variable.
inventoryDuplicateVariable :: Text -> Text -> CLIError
inventoryDuplicateVariable path variable =
  mkError InventoryDuplicateVariable $
    "Inventory " <> path <> " gives a value to variable " <> variable <> " more than once. Keep only one."

-- | Arguments: first path, second path, rendered attributes.
inventorySameAttributes :: Text -> Text -> Text -> CLIError
inventorySameAttributes firstPath secondPath attributes =
  mkError InventorySameAttributes $
    "Inventories "
      <> firstPath
      <> " and "
      <> secondPath
      <> " have the same attributes ("
      <> attributes
      <> "). Merge them, or change the attributes of one of them."

-- | One example error per 'CLIErrorType', built by the real message builders
-- with placeholders in place of runtime values. The match is total, so a new
-- error type without a catalogue row is caught by @-Wincomplete-patterns@.
catalogueEntry :: CLIErrorType -> CLIError
catalogueEntry = \case
  ParseError -> parseErrorMessage pathPlaceholder "<decode error>"
  FileDoesNotExist -> fileNotFoundMessage pathPlaceholder
  GraphMismatched -> graphMismatched "<source>" "<target>" "<connection type>" "<connection type>"
  GraphParallel -> graphParallel "<source>" "<target>" "<connection types>"
  GraphSelfReferential -> graphSelfReferential "<service>"
  GraphDuplicate -> graphDuplicate "<kind>" "<name>"
  UnknownContextFilter -> unknownContextFilter "<context>"
  VariableNotFound -> variableNotFound "<variable>"
  CiliumMissingService -> resolutionError (MissingService "<source>" "<target>")
  CiliumUnreachableService -> resolutionError (UnreachableService "<source>" "<target>")
  CiliumMissingCidrSet -> resolutionError (MissingCidrSet "<source>" "<cidr-set>")
  CiliumMissingEntity -> resolutionError (MissingEntity "<source>" "<entity>")
  PumlInvalidProp ->
    pumlValidationError $
      InvalidPumlProp
        InvalidPumlPropError
          { name = "<service>"
          , propKey = "<prop>"
          , providedValue = "<value>"
          , supportedValues = ["<supported values>"]
          }
  PumlUnknownProp ->
    pumlValidationError $
      UnknownPumlProp UnknownPumlPropError {name = "<service>", propKey = "<prop>"}
  InventoryDirectoryMissing -> inventoryDirectoryMissing pathPlaceholder
  DeclarationsFileMissing -> declarationsFileMissing pathPlaceholder
  DeclarationDuplicate -> declarationDuplicate declarationsPathPlaceholder "<variable>"
  DeclarationUnknownType -> declarationUnknownType declarationsPathPlaceholder "<variable>" "<type>"
  InventoryUndeclaredVariable -> inventoryUndeclaredVariable declarationsPathPlaceholder pathPlaceholder "<variable>"
  InventoryInvalidValue -> inventoryInvalidValue pathPlaceholder "<variable>" "<value>" "<type>" "<reason>"
  InventoryNullOnRequired -> inventoryNullOnRequired declarationsPathPlaceholder pathPlaceholder "<variable>"
  InventoryMissingInLeaf -> inventoryMissingInLeaf pathPlaceholder "<variable>"
  ReferenceUndeclared -> referenceUndeclared declarationsPathPlaceholder "<kind>" "<name>" "<variable>"
  ReferenceTypeMismatch -> referenceTypeMismatch declarationsPathPlaceholder "<kind>" "<name>" "<variable>" "<expected type>" "<declared type>"
  InventoryDuplicateVariable -> inventoryDuplicateVariable pathPlaceholder "<variable>"
  InventorySameAttributes -> inventorySameAttributes pathPlaceholder pathPlaceholder "<attributes>"

-- | Rendered like the runtime paths (see 'renderPath'), so the quotes match what the CLI prints.
pathPlaceholder :: Text
pathPlaceholder = quote "<path>"

-- | A path for an error message, quoted and readable (see 'quote').
-- The decoding is lenient: a byte that is not valid UTF-8 becomes U+FFFD,
-- so that the rest of the path stays readable.
renderPath :: OsPath -> Text
renderPath path =
  decodeWith (mkUTF8 TransliterateCodingFailure) (mkUTF16le TransliterateCodingFailure) path
    & either (const "") T.pack
    & quote

-- | The path of @variables.kdl@, rendered like 'pathPlaceholder'. A separate
-- name, because some messages give two paths.
declarationsPathPlaceholder :: Text
declarationsPathPlaceholder = quote "<variables.kdl path>"

-- | Every error, sorted by code. Rows that share a code keep constructor order.
errorCatalogue :: List CLIError
errorCatalogue = List.sortOn (.errorCode) (map catalogueEntry [minBound .. maxBound])

-- | Render errors as a markdown table, for the manual.
renderCatalogueMarkdown :: List CLIError -> Text
renderCatalogueMarkdown errors =
  T.unlines $
    "| Code | Message |"
      : "|------|---------|"
      : map row errors
  where
    row err = "| " <> codeCell err.errorCode <> " | " <> escape err.errorMessage <> " |"
    codeCell (ErrorCode c) = "KITAB-" <> display c
    escape = T.replace "|" "\\|" . T.replace ">" "&gt;" . T.replace "<" "&lt;"
