module Main (main) where

import Test.Tasty

import Test.CLI.DumpTests qualified as DumpTests
import Test.CLI.ErrorTests qualified as ErrorTests
import Test.DeclarationCheckTests qualified as DeclarationCheckTests
import Test.Driver.CiliumTests qualified as Driver.CiliumTests
import Test.Driver.DeclarationsTests qualified as Driver.DeclarationsTests
import Test.Driver.VariableTests qualified as Driver.VariableTests
import Test.InventoryTests qualified as InventoryTests
import Test.ModelTests qualified as ModelTests
import Test.ParserTests qualified as ParserTests
import Test.Render.CiliumTests qualified as Render.CiliumTests
import Test.Render.GEXFTests qualified as Render.GEXFTests
import Test.Render.PumlTests qualified as Render.PumlTests
import Test.VariableTypeTests qualified as VariableTypeTests

main :: IO Unit
main =
  defaultMain $
    testGroup
      "Kitab Tests"
      [ testGroup "Model Tests" modelTests
      , testGroup "Render Tests" renderTests
      , testGroup "Driver Tests" driverTests
      ]

modelTests :: List TestTree
modelTests =
  [ ModelTests.test
  , DumpTests.test
  , ErrorTests.test
  , ParserTests.test
  , InventoryTests.test
  , VariableTypeTests.test
  , DeclarationCheckTests.test
  ]

renderTests :: List TestTree
renderTests =
  [ Render.PumlTests.test
  , Render.CiliumTests.test
  , Render.GEXFTests.test
  ]

driverTests :: List TestTree
driverTests =
  [ Driver.CiliumTests.test
  , Driver.VariableTests.test
  , Driver.DeclarationsTests.test
  ]
