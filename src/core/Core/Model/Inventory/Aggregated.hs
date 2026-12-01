module Core.Model.Inventory.Aggregated
  ( AggregatedInventory (..)
  , mergeInventories
  , mergeForAttributes
  , leafInventories
  , lookup
  ) where

import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Prelude hiding (lookup)

import Core.Model.Inventory
import Core.Model.Inventory.Selector
import Core.Model.InventoryVariable

data AggregatedInventory = AggregatedInventory
  { aggregatedAttributes :: Map Text Text
  , aggregatedVars :: Map VariableName InventoryVariable
  }
  deriving stock (Eq, Ord, Show)

-- This uses 'Map.union' which is left-biased, which means that in case
-- of duplicates, the currently-processed element will be preferred
-- to the accumulator.
mergeInventories
  :: Selector Cloud
  -> Selector Region
  -> Selector Environment
  -> List Inventory
  -> AggregatedInventory
mergeInventories cloudSelector regionSelector environmentSelector inventories =
  let selectorQuery =
        Map.fromList $
          selectorToArg "cloud" cloudSelector
            <> selectorToArg "region" regionSelector
            <> selectorToArg "env" environmentSelector
  in AggregatedInventory
       { aggregatedAttributes = selectorQuery
       , aggregatedVars = mergeForAttributes selectorQuery inventories
       }

-- | The variables of each inventory whose attributes are a submap of the
-- given attributes. The most specific inventory wins.
mergeForAttributes :: Map Text Text -> List Inventory -> Map VariableName InventoryVariable
mergeForAttributes attributes inventories =
  inventories
    & List.filter (\inventory -> inventory.attributes `Map.isSubmapOf` attributes)
    & List.sortOn (\inventory -> Down (Map.size inventory.attributes))
    & List.foldl' (\acc inventory -> Map.union acc inventory.vars) Map.empty

-- | The inventories whose attribute set is not a strict subset of the
-- attribute set of another inventory. The input order is kept.
leafInventories :: List InventoryFile -> List InventoryFile
leafInventories inventoryFiles =
  filter (\candidate -> not (any (isStrictlyMoreSpecific candidate) inventoryFiles)) inventoryFiles
  where
    isStrictlyMoreSpecific candidate other =
      candidate.attributes `Map.isSubmapOf` other.attributes && candidate.attributes /= other.attributes

-- | Turn a selector into a single keyed attribute, or nothing when unset.
selectorToArg :: Text -> Selector a -> List (Tuple2 Text Text)
selectorToArg key selector = case selector.value of
  Nothing -> []
  Just value -> [(key, value)]

lookup
  :: AggregatedInventory
  -> VariableName
  -> Maybe InventoryVariable
lookup AggregatedInventory {aggregatedVars} var = Map.lookup var aggregatedVars
