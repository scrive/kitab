{-# LANGUAGE RecordWildCards #-}

-- |
--   CLI Errors are given three-digit codes to help with referencing in search engines (especially tickets) and messaging applications.
--   These numbers are picked at random.
module CLI.Error where

import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.Set qualified as Set
import Data.Text qualified as T
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error)
import Effectful.Error.Static qualified as Error
import KDL (DecodeError, renderDecodeError)
import System.OsPath
import Validation (Validation (..))

import Core.Model.ContextName
import Core.Model.InventoryVariable
import Core.Model.Reference (Reference (..))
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
noFileAtProvidedLocation path = fileNotFoundMessage (T.show path)

-- | Takes the rendered path, so the error catalogue can pass a placeholder.
fileNotFoundMessage :: Text -> CLIError
fileNotFoundMessage path =
  mkError FileDoesNotExist $
    "Could not find file at " <> path <> "."

kdlParseError :: OsPath -> DecodeError -> CLIError
kdlParseError path decodeError = parseErrorMessage (T.show path) (renderDecodeError decodeError)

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

-- | Rendered like the runtime 'OsPath' (with 'T.show'), so the quotes match what the CLI prints.
pathPlaceholder :: Text
pathPlaceholder = T.show ("<path>" :: Text)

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
