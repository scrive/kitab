module Core.Model.VariableDeclaration where

import Core.Model.InventoryVariable
import Core.Model.VariableType

-- | One entry of @variables.kdl@: the name, type, description and
-- optionality of an inventory variable.
data VariableDeclaration = VariableDeclaration
  { name :: VariableName
  , typeName :: TypeName
  , optional :: Bool
  -- ^ An optional variable can have the value @#null@ in an inventory.
  , description :: Text
  }
  deriving stock (Eq, Ord, Show)
