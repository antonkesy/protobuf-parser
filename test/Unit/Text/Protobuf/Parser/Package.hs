module Unit.Text.Protobuf.Parser.Package (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Package

allTests :: [Test]
allTests =
  [ TestLabel "package" testPackage
  ]

testPackage :: Test
testPackage = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parsePackage "" ""))
  assertEqual
    "missing package name"
    False
    (isRight (parse parsePackage "" "package"))
  assertEqual
    "missing ';'"
    False
    (isRight (parse parsePackage "" "package foo.bar"))
  assertEqual
    "Simple"
    "foo"
    (fromRight "incorrect" (parse parsePackage "" "package foo;"))
  assertEqual
    "Complex"
    "foo.bar"
    (fromRight "incorrect" (parse parsePackage "" "package foo.bar;"))
  assertEqual
    "does not swallow the next definition"
    False
    (isRight (parse parsePackage "" "package foo\nmessage B { int32 a = 1; }"))
  assertEqual
    "stops at the name"
    "foo"
    (fromRight "incorrect" (parse parsePackage "" "package foo;\nmessage B {}"))
