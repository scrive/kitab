module Test.VariableTypeTests (test) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IP (toIPv6)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Numeric (showHex)
import Test.Tasty
import Test.Tasty.QuickCheck

import Core.Model.VariableType
import Test.Utils

test :: TestTree
test =
  testGroup
    "Variable types"
    [ testGroup
        "fqdn"
        [ testProperty "A name of valid labels is accepted" $
            forAll genFqdn (isValid fqdnType)
        , testProperty "A trailing dot is accepted" $
            forAll genFqdn (\name -> isValid fqdnType (name <> "."))
        , testProperty "A character other than a letter, a digit, '-' or '.' is rejected" . forAll genFqdn $
            ( \name ->
                forAll (elements forbiddenFqdnChars) $ \c ->
                  forAll (choose (0, T.length name)) $ \position ->
                    isInvalid fqdnType (insertAt position (T.singleton c) name)
            )
        , testProperty "A label that starts or ends with '-' is rejected, in any position" . forAll genFqdn $
            ( \name ->
                let labels = T.splitOn "." name
                in forAll (choose (0, length labels - 1)) $ \index ->
                     let withLabel change = T.intercalate "." (zipWith (\i fqdnLabel -> if i == index then change fqdnLabel else fqdnLabel) [0 ..] labels)
                     in isInvalid fqdnType (withLabel ("-" <>)) .&&. isInvalid fqdnType (withLabel (<> "-"))
            )
        , testProperty "A label of 64 characters is rejected" $
            forAll genFqdn (\name -> isInvalid fqdnType (T.replicate 64 "a" <> "." <> name))
        , testProperty "A name of more than 253 characters is rejected" $
            forAll genLabel (isInvalid fqdnType . longName)
        , testThat "Valid examples" $
            traverse_
              (assertAccepted fqdnType)
              [ "master.prod-kontrakcja-cache-valkey-9eb262.wxdau6.euw1.cache.amazonaws.com"
              , name253
              , name253 <> "."
              ]
        , testThat "Invalid examples" $
            traverse_
              (assertRejected fqdnType)
              ["", ".", "a..b", "a.example.com..", "a-.example.com", "a.-b.example.com", "10.0.0.0/24", "a" <> name253]
        ]
    , testGroup
        "cidr"
        [ testProperty "An IPv4 range is accepted" $
            forAll genIPv4 (\address -> forAll (choose (0, 32)) (isValid cidrType . withPrefix address))
        , testProperty "An IPv6 range is accepted" $
            forAll genIPv6 (\address -> forAll (choose (0, 128)) (isValid cidrType . withPrefix address))
        , testProperty "An IPv6 range in long form and in mixed case is accepted" $
            forAll genLongIPv6 (\address -> forAll (choose (0, 128)) (isValid cidrType . withPrefix address))
        , testProperty "An IPv4 prefix longer than 32 is rejected" $
            forAll genIPv4 (\address -> forAll (choose (33, 999)) (isInvalid cidrType . withPrefix address))
        , testProperty "An IPv6 prefix longer than 128 is rejected" $
            forAll genIPv6 (\address -> forAll (choose (129, 999)) (isInvalid cidrType . withPrefix address))
        , testProperty "An IPv4 octet larger than 255 is rejected" . forAll (vectorOf 3 (choose (0, 255))) $
            ( \octets ->
                forAll (choose (256, 999)) $ \badOctet ->
                  forAll (choose (0, 3)) $ \position ->
                    forAll (choose (0, 32)) $ \prefix ->
                      isInvalid cidrType (withPrefix (renderOctets (insertListAt position badOctet octets)) prefix)
            )
        , testProperty "An address with no prefix is rejected" $
            forAll (oneof [genIPv4, genIPv6]) (isInvalid cidrType)
        , testProperty "Spaces before or after a range are rejected" . forAll genCidr $
            ( \cidr ->
                forAll (elements [" ", "\t", "\n"]) $ \space ->
                  isInvalid cidrType (space <> cidr) .&&. isInvalid cidrType (cidr <> space)
            )
        , testThat "Valid examples" $
            traverse_ (assertAccepted cidrType) ["::/0", "10.110.20.5/24", "::ffff:10.0.0.1/128"]
        , testThat "Invalid examples" $
            traverse_ (assertRejected cidrType) ["", "example.com"]
        ]
    , testThat "The built-in table holds cidr and fqdn" $
        assertEqual "Built-in type names" ["cidr", "fqdn"] (Map.keys builtinTypes)
    ]

isValid :: VariableType -> Text -> Property
isValid variableType value = counterexample (T.unpack value) (variableType.validate value === Right ())

isInvalid :: VariableType -> Text -> Property
isInvalid variableType value = counterexample (T.unpack value) (isLeft (variableType.validate value))

assertAccepted :: VariableType -> Text -> TestEff Unit
assertAccepted variableType value =
  assertEqual (T.unpack (display variableType.typeName <> " accepts " <> T.show value)) (Right ()) (variableType.validate value)

assertRejected :: VariableType -> Text -> TestEff Unit
assertRejected variableType value =
  assertBool (T.unpack (display variableType.typeName <> " rejects " <> T.show value)) (isLeft (variableType.validate value))

-- * FQDN generators

labelEdgeChars :: List Char
labelEdgeChars = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']

-- | 1 to 63 characters, with no '-' at the start or at the end.
genLabel :: Gen Text
genLabel = do
  size <- choose (1, 63)
  if size == 1
    then T.singleton <$> elements labelEdgeChars
    else do
      first <- elements labelEdgeChars
      middle <- vectorOf (size - 2) (elements ('-' : labelEdgeChars))
      lastChar <- elements labelEdgeChars
      pure (T.pack (first : middle <> [lastChar]))

-- | 1 to 3 labels: at most 3 * 63 + 2 = 191 characters.
genFqdn :: Gen Text
genFqdn = do
  count <- choose (1, 3)
  T.intercalate "." <$> vectorOf count genLabel

-- | 3 labels of 63 characters and 1 label of 61 characters: exactly 253
-- characters, the longest name that is accepted.
name253 :: Text
name253 = T.intercalate "." (replicate 3 (T.replicate 63 "a") <> [T.replicate 61 "b"])

-- | Repeat the label until the name is longer than 253 characters.
-- @count@ labels give @count * (length + 1) - 1@ characters.
longName :: Text -> Text
longName fqdnLabel =
  let count = 254 `div` (T.length fqdnLabel + 1) + 1
  in T.intercalate "." (replicate count fqdnLabel)

-- | Printable ASCII characters that are not allowed in a name.
forbiddenFqdnChars :: List Char
forbiddenFqdnChars =
  filter (\c -> not (isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '.')) [' ' .. '~']

insertAt :: Int -> Text -> Text -> Text
insertAt position inserted text =
  let (before, rest) = T.splitAt position text
  in before <> inserted <> rest

-- * CIDR generators

genIPv4 :: Gen Text
genIPv4 = renderOctets <$> vectorOf 4 (choose (0, 255))

-- | Joined by hand, so that an octet larger than 255 stays as written.
renderOctets :: List Int -> Text
renderOctets octets = T.intercalate "." (map T.show octets)

-- | Rendered by iproute, with the "::" compression.
genIPv6 :: Gen Text
genIPv6 = do
  groups <- vectorOf 8 (oneof [pure 0, choose (0, 65535)])
  pure (T.show (toIPv6 groups))

genCidr :: Gen Text
genCidr =
  oneof
    [ withPrefix <$> genIPv4 <*> choose (0, 32)
    , withPrefix <$> genIPv6 <*> choose (0, 128)
    ]

-- | Eight groups, with or without leading zeros, and letters in random case.
genLongIPv6 :: Gen Text
genLongIPv6 = do
  groups <- vectorOf 8 (choose (0, 65535 :: Int))
  padded <- arbitrary
  rendered <- forM groups $ \group -> do
    let hex = T.pack (showHex group "")
    let digits = if padded then T.justifyRight 4 '0' hex else hex
    upper <- arbitrary
    pure (if upper then T.toUpper digits else digits)
  pure (T.intercalate ":" rendered)

withPrefix :: Text -> Int -> Text
withPrefix address prefix = address <> "/" <> T.show prefix

insertListAt :: Int -> a -> List a -> List a
insertListAt position x xs =
  let (before, rest) = splitAt position xs
  in before <> [x] <> rest
