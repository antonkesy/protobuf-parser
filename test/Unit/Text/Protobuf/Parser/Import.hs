module Unit.Text.Protobuf.Parser.Import (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Import
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "import" testImport
  ]

testDefault :: Import
testDefault = Import DefaultImport "TestDefault"

simplePath :: ImportPath
simplePath = "path.proto"

complexPath :: ImportPath
complexPath = "google/protobuf/descriptor.proto"

testImport :: Test
testImport = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseImport "" ""))
  assertEqual
    "missing path"
    False
    (isRight (parse parseImport "" "import"))
  assertEqual
    "missing 'proto;'"
    False
    (isRight (parse parseImport "" "import \"path\""))
  assertEqual
    "missing 'proto'"
    False
    (isRight (parse parseImport "" "import \"path\";"))
  assertEqual
    "missing ';'"
    False
    (isRight (parse parseImport "" "import \"path.proto\""))
  assertEqual
    "missing proto"
    (Import DefaultImport simplePath)
    (fromRight testDefault (parse parseImport "" ("import \"" ++ simplePath ++ "\";")))
  assertEqual
    "simple path"
    (Import DefaultImport simplePath)
    (fromRight testDefault (parse parseImport "" ("import \"" ++ simplePath ++ "\";")))
  assertEqual
    "complex path"
    (Import DefaultImport complexPath)
    (fromRight testDefault (parse parseImport "" ("import \"" ++ complexPath ++ "\";")))
  assertEqual
    "public"
    (Import PublicImport simplePath)
    (fromRight testDefault (parse parseImport "" "import public \"path.proto\";"))
  assertEqual
    "weak"
    (Import WeakImport simplePath)
    (fromRight testDefault (parse parseImport "" "import weak 'path.proto';"))
  assertEqual
    "public and weak"
    False
    (isRight (parse parseImport "" "import public weak \"path.proto\";"))
  assertEqual
    "split path"
    (Import DefaultImport complexPath)
    (fromRight testDefault (parse parseImport "" "import \"google/protobuf/\" \"descriptor.proto\";"))
