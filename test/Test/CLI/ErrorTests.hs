module Test.CLI.ErrorTests (test) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Tasty

import CLI.Error
import Core.Model.Inventory.Check (DeclarationError (..), UseSite (..))
import Core.Quote (quote)
import Test.Utils

test :: TestTree
test =
  testGroup
    "Declaration errors"
    [ testThat "Each declaration error has its code" testDeclarationErrorCodes
    , testThat "Declaration errors name variables.kdl by its path" testDeclarationErrorsNamePath
    , testThat "quote keeps letters readable and escapes control characters" testQuote
    ]

testDeclarationErrorCodes :: TestEff Unit
testDeclarationErrorCodes = do
  assertEqual "Missing inventory directory" (ErrorCode 596) (inventoryDirectoryMissing "\"inventory\"").errorCode
  assertEqual "Missing variables.kdl" (ErrorCode 607) (declarationsFileMissing "\"variables.kdl\"").errorCode
  assertEqual
    "Codes of the checks 1 to 10"
    (map ErrorCode [618, 629, 641, 652, 664, 705, 716, 675, 683, 694])
    ( map
        (\e -> (declarationError "\"variables.kdl\"" e).errorCode)
        [ DuplicateDeclaration "x"
        , UnknownType "x" "port"
        , UndeclaredInInventory "a.kdl" "x"
        , InvalidValue "a.kdl" "x" "10.0.0.0/24" "fqdn" "reason"
        , NullOnRequired "a.kdl" "x"
        , DuplicateInInventory "a.kdl" "x"
        , SameAttributes "a.kdl" "b.kdl" (Map.fromList [("cloud", "a")])
        , MissingInLeaf "a.kdl" "x"
        , UndeclaredReference (InService "svc") "x"
        , TypeMismatch (InCidrSet "db") "x" "cidr" "fqdn"
        ]
    )

testDeclarationErrorsNamePath :: TestEff Unit
testDeclarationErrorsNamePath = do
  let path = "\"inventory/variables.kdl\""
  forM_
    [ DuplicateDeclaration "x"
    , UnknownType "x" "port"
    , UndeclaredInInventory "\"a.kdl\"" "x"
    , NullOnRequired "\"a.kdl\"" "x"
    , UndeclaredReference (InService "svc") "x"
    , TypeMismatch (InCidrSet "db") "x" "cidr" "fqdn"
    ]
    $ \e ->
      assertBool
        ("The message names the path: " <> show e)
        (T.isInfixOf path (declarationError path e).errorMessage)

testQuote :: TestEff Unit
testQuote = do
  assertEqual "Letters of all scripts stay as they are" "\"例え.jp\"" (quote "例え.jp")
  assertEqual "A newline and a tab are escaped" "\"a\\nb\\tc\"" (quote "a\nb\tc")
  assertEqual "A quote and a backslash are escaped" "\"a\\\"b\\\\c\"" (quote "a\"b\\c")
