module CLI.Cmd.Generate
  ( GenerateOptions (..)
  , OutputFormat (..)
  , runGenerate
  , prepareModel
  , supportedOutputFormats
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Effectful
import Effectful.Console.ByteString (Console)
import Effectful.Environment
import Effectful.Error.Static (Error)
import Effectful.FileSystem
import Effectful.FileSystem qualified as FileSystem
import System.OsPath
import System.OsPath qualified as OsPath

import CLI.Error
import Core.Graph
import Core.Model.ContextName
import Core.Model.Inventory.Aggregated
import Core.Model.Inventory.Selector (Selector (..))
import Driver.Cilium
import Driver.Colours
import Driver.Declarations (loadCheckedInventories)
import Driver.Environment qualified as Driver
import Driver.GEXF
import Driver.Inventory
import Driver.Output (printWarnings)
import Driver.Parsing (parseInputs)
import Driver.Puml
import Driver.Variable
import Driver.Verbosity (computeVerbosity, isVerbose)
import Parser.V1.Types

data GenerateOptions = GenerateOptions
  { quiet :: Bool
  , versionStamp :: Bool
  , format :: OutputFormat
  , outputDir :: OsPath
  , contextFilters :: List ContextName
  , cloud :: Maybe Text
  , region :: Maybe Text
  , environment :: Maybe Text
  , inventory :: Maybe OsPath
  , inputs :: List OsPath
  }
  deriving stock (Eq, Ord, Show)

data OutputFormat
  = PumlFormat
  | CiliumFormat
  | GexfFormat
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance Display OutputFormat where
  displayBuilder = \case
    PumlFormat -> "puml"
    CiliumFormat -> "cilium"
    GexfFormat -> "gexf"

supportedOutputFormats :: Map Text OutputFormat
supportedOutputFormats =
  [minBound .. maxBound]
    <&> (\connType -> (display connType, connType))
    & Map.fromList

runGenerate
  :: (Console :> es, FileSystem :> es, Error (NonEmpty CLIError) :> es, Environment :> es)
  => GenerateOptions
  -> Eff es Unit
runGenerate options = do
  environment <- Driver.getEnvironment
  coloursSettings <- computeTerminalColoursSettings environment.noColors
  let verbosity = computeVerbosity options.quiet environment.debug
  outputDirectory <- OsPath.decodeUtf options.outputDir
  FileSystem.createDirectoryIfMissing True outputDirectory
  allDeclarations <- partitionDeclarations <$> parseInputs options.inputs
  inventories <- concat <$> traverse (\dir -> loadCheckedInventories dir allDeclarations) options.inventory
  let aggregatedInventory =
        mergeInventories
          (Selector options.cloud)
          (Selector options.region)
          (Selector options.environment)
          inventories
  when (isVerbose verbosity) $ printInventory coloursSettings aggregatedInventory
  (model, warnings) <- prepareModel aggregatedInventory allDeclarations
  printWarnings verbosity warnings
  case options.format of
    PumlFormat -> renderToPuml model options.outputDir options.versionStamp verbosity
    CiliumFormat -> renderToCilium options.contextFilters model options.outputDir options.versionStamp verbosity
    GexfFormat -> renderToGEXF model options.outputDir options.versionStamp verbosity

-- | 0. Reject duplicate names among the declarations
--   1. Resolve inventory variables of Services and CIDR Sets, removing the
--      ones that are absent from the inventory and the edges towards them
--   2. Assemble the render model, and validate its connection graph.
-- Accumulated 'CLIError's are thrown on any unresolved variable or graph inconsistency,
-- so that the format-specific renderers downstream operate on a known-good model.
-- Also returns the warnings about removed declarations and edges.
prepareModel
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> Declarations
  -> Eff es (Tuple2 PreparedModel (List Text))
prepareModel aggregatedInventory declarations = do
  throwOnFailure graphValidationError $
    checkDeclaredNames declarations.services declarations.cidrs
  resolved <- resolveDeclarations aggregatedInventory declarations.services declarations.cidrs
  let result = buildPreparedModel resolved.services declarations.entities resolved.cidrs declarations.contexts
  model <- throwOnFailure graphValidationError result
  pure (model, resolved.warnings)
