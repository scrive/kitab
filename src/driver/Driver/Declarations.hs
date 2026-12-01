-- | Load @variables.kdl@ and check the inventories against it, before the
-- resolution of the variables.
module Driver.Declarations
  ( loadCheckedInventories
  , loadVariableDeclarations
  ) where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text.Encoding qualified as T
import Effectful
import Effectful.Error.Static (Error)
import Effectful.Error.Static qualified as Error
import Effectful.FileSystem (FileSystem)
import Effectful.FileSystem qualified as FileSystem
import Effectful.FileSystem.IO.ByteString qualified as FileSystem
import KDL qualified
import System.OsPath (OsPath, (</>))
import System.OsPath qualified as OsPath

import CLI.Error (CLIError, declarationError, declarationsFileMissing, inventoryDirectoryMissing, kdlParseError, renderPath)
import Core.Model.Inventory
import Core.Model.Inventory.Check
import Core.Model.VariableDeclaration
import Driver.Inventory (declarationsFileName, getInventoryFiles)
import Parser.V1.Types (Declarations (..))
import Parser.V1.VariableDeclaration (variablesDecoder)

-- | Read @<dir>/variables.kdl@ and the inventory files of the directory, and
-- run the checks with the variable uses of the definition files. All the
-- errors are thrown together. Returns the inventories, where each value with
-- no description has the description of its declaration.
loadCheckedInventories
  :: (Error (NonEmpty CLIError) :> es, FileSystem :> es)
  => OsPath
  -> Declarations
  -> Eff es (List Inventory)
loadCheckedInventories inventoryDir definitions = do
  variableDeclarations <- loadVariableDeclarations inventoryDir
  inventoryFiles <- getInventoryFiles inventoryDir
  let uses = varUses definitions.services definitions.cidrs
  case nonEmpty (checkDeclarations variableDeclarations inventoryFiles uses) of
    Just errors -> Error.throwError (fmap (declarationError (renderPath (inventoryDir </> declarationsFileName))) errors)
    Nothing -> pure (map (\inventoryFile -> withDeclaredDescriptions variableDeclarations (toInventory inventoryFile)) inventoryFiles)

-- | Read @<dir>/variables.kdl@. KITAB-596 if the directory does not exist,
-- KITAB-607 if the file does not exist, KITAB-234 if it does not parse.
loadVariableDeclarations
  :: (Error (NonEmpty CLIError) :> es, FileSystem :> es)
  => OsPath
  -> Eff es (List VariableDeclaration)
loadVariableDeclarations inventoryDir = do
  directoryPath <- OsPath.decodeUtf inventoryDir
  directoryExists <- FileSystem.doesDirectoryExist directoryPath
  unless directoryExists $
    Error.throwError (NE.singleton (inventoryDirectoryMissing (renderPath inventoryDir)))
  let declarationsPath = inventoryDir </> declarationsFileName
  filePath <- OsPath.decodeUtf declarationsPath
  exists <- FileSystem.doesFileExist filePath
  unless exists $
    Error.throwError (NE.singleton (declarationsFileMissing (renderPath declarationsPath)))
  fileContent <- FileSystem.readFile filePath
  case KDL.decodeWith (KDL.document variablesDecoder) (T.decodeUtf8 fileContent) of
    Right variableDeclarations -> pure variableDeclarations
    Left err -> Error.throwError (NE.singleton (kdlParseError declarationsPath err))
