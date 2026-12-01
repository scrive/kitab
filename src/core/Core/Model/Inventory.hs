{-# LANGUAGE DuplicateRecordFields #-}

module Core.Model.Inventory where

import Data.Map.Strict qualified as Map

import Core.Model.InventoryVariable

data Inventory = Inventory
  { attributes :: Map Text Text
  , vars :: Map VariableName InventoryVariable
  }
  deriving stock (Eq, Ord, Show)

emptyInventory :: Inventory
emptyInventory =
  Inventory
    { attributes = Map.empty
    , vars = Map.empty
    }

-- | An inventory as written in its file. The checks need the path (for the
-- messages) and each @var@ node, duplicates included.
data InventoryFile = InventoryFile
  { path :: Text
  -- ^ Rendered with 'Core.Quote.quote', for the error messages.
  , attributes :: Map Text Text
  , varList :: List InventoryVariable
  -- ^ In file order, duplicates kept.
  }
  deriving stock (Eq, Show)

-- | When a variable occurs more than once, the last one wins.
toInventory :: InventoryFile -> Inventory
toInventory inventoryFile =
  Inventory
    { attributes = inventoryFile.attributes
    , vars = Map.fromList (fmap (\var -> (var.name, var)) inventoryFile.varList)
    }
