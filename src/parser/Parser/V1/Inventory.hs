module Parser.V1.Inventory where

import KDL

import Core.Model.Inventory
import Core.Model.InventoryVariable

-- | Takes the rendered path of the file, kept in the result for the messages.
inventoryFileDecoder :: Text -> NodeListDecoder InventoryFile
inventoryFileDecoder path = KDL.nodeWith "inventory" $ do
  attributes <- remainingPropsWith KDL.string
  varList <- KDL.children (KDL.many varDecoder)
  pure InventoryFile {path, attributes, varList}

inventoryDecoder :: NodeListDecoder Inventory
inventoryDecoder = toInventory <$> inventoryFileDecoder ""

varDecoder :: NodeListDecoder InventoryVariable
varDecoder = KDL.nodeWith "var" $ do
  name <- KDL.argWith variableNameDecoder
  value <- KDL.children $ KDL.argAt "value"
  description <- KDL.children . KDL.optional . KDL.argAt $ "description"
  pure InventoryVariable {name, value, description}

variableNameDecoder :: ValueDecoder VariableName
variableNameDecoder =
  VariableName <$> KDL.string
