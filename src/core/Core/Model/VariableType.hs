-- | Types of inventory variables, and their validation.
--
-- A variable declaration refers to its type by name. The name is looked up
-- in a table of types. Today the table holds only the built-in types.
module Core.Model.VariableType
  ( TypeName (..)
  , VariableType (..)
  , fqdnTypeName
  , cidrTypeName
  , fqdnType
  , cidrType
  , builtinTypes
  ) where

import Control.DeepSeq (NFData)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IP (IPRange)
import Data.Map.Strict qualified as Map
import Data.String
import Data.Text qualified as T
import Text.Read (readMaybe)

import Core.Quote (quote)

newtype TypeName = TypeName Text
  deriving newtype (Eq, Ord, Show, IsString, Display, NFData)

data VariableType = VariableType
  { typeName :: TypeName
  , validate :: Text -> Either Text Unit
  -- ^ 'Left' holds the reason, for the error message.
  }

fqdnTypeName :: TypeName
fqdnTypeName = "fqdn"

cidrTypeName :: TypeName
cidrTypeName = "cidr"

builtinTypes :: Map TypeName VariableType
builtinTypes =
  [fqdnType, cidrType]
    <&> (\variableType -> (variableType.typeName, variableType))
    & Map.fromList

-- | A DNS name. Labels of ASCII letters, digits and @-@, separated by @.@.
-- No label is empty, and no label starts or ends with @-@. A label has at
-- most 63 characters, and the name has at most 253 characters, without one
-- trailing @.@ (RFC 1035).
fqdnType :: VariableType
fqdnType = VariableType {typeName = fqdnTypeName, validate = validateFqdn}

validateFqdn :: Text -> Either Text Unit
validateFqdn value = do
  let name = fromMaybe value (T.stripSuffix "." value)
  when (T.null name) $ Left "the name is empty"
  when (T.length name > 253) $ Left "the name is longer than 253 characters"
  traverse_ validateLabel (T.splitOn "." name)
  where
    -- Labels are quoted with 'quote', as the value is in the error message,
    -- so that both read the same.
    validateLabel label = do
      when (T.null label) $ Left "the name has an empty label"
      when (T.length label > 63) $ Left ("the label " <> quote label <> " is longer than 63 characters")
      unless (T.all isLabelChar label) $
        Left ("the label " <> quote label <> " has characters other than ASCII letters, digits and '-'")
      when (T.isPrefixOf "-" label || T.isSuffixOf "-" label) $
        Left ("the label " <> quote label <> " starts or ends with '-'")
    isLabelChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-'

-- | An IPv4 or IPv6 range in CIDR notation. The prefix length is required.
-- Host bits can be set: the value is kept as written.
cidrType :: VariableType
cidrType = VariableType {typeName = cidrTypeName, validate = validateCidr}

validateCidr :: Text -> Either Text Unit
validateCidr value = do
  -- iproute skips spaces around the value, but Cilium does not accept them.
  when (T.strip value /= value) $ Left "the value has spaces before or after it"
  -- iproute reads an address with no prefix as a host range.
  unless (T.isInfixOf "/" value) $ Left "the value has no /prefix"
  case readMaybe @IPRange (T.unpack value) of
    Nothing -> Left "the value is not an IPv4 or IPv6 range with a valid prefix length"
    Just _ -> Right ()
