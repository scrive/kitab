module Parser.V1.VariableDeclaration
  ( variablesDecoder
  , variableDeclarationDecoder
  ) where

import KDL (NodeListDecoder)
import KDL qualified

import Core.Model.VariableDeclaration
import Core.Model.VariableType
import Parser.V1.Inventory (variableNameDecoder)

-- | Decode the @variables@ node of @variables.kdl@.
--
-- The order of the file and the duplicates are kept: the check pass reports
-- the duplicates.
variablesDecoder :: NodeListDecoder (List VariableDeclaration)
variablesDecoder =
  KDL.nodeWith "variables" $
    KDL.children (KDL.many variableDeclarationDecoder)

variableDeclarationDecoder :: NodeListDecoder VariableDeclaration
variableDeclarationDecoder = KDL.nodeWith "var" $ do
  name <- KDL.argWith variableNameDecoder
  typeName <- KDL.children $ TypeName <$> KDL.argAt "type"
  description <- KDL.children $ KDL.argAt "description"
  isOptional <- KDL.children $ fromMaybe False <$> KDL.optional (KDL.argAt "optional")
  pure VariableDeclaration {name, typeName, optional = isOptional, description}
