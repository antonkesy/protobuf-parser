module Unit.Text.Protobuf.Parser.Type (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "numberParser" testNumberParser,
    TestLabel "protoName" testProtoName,
    TestLabel "protoFullName" testProtoFullName,
    TestLabel "scalarType" testSclarType,
    TestLabel "dataType" testDataType,
    TestLabel "map" testMap,
    TestLabel "custom name" testCustomName
  ]

testNumberParser :: Test
testNumberParser = TestCase $ do
  assertEqual
    "nan"
    False
    (isRight (parse protoNumber "" "a"))
  assertEqual
    "negative"
    False
    (isRight (parse protoNumber "" "-42"))
  assertEqual
    "acceptedValue42"
    42
    (fromRight 0 (parse protoNumber "" "42"))
  -- https://protobuf.dev/programming-guides/proto3/#assigning
  -- Range from 1 to 536,870,911
  assertEqual
    "min"
    1
    (fromRight 0 (parse protoNumber "" "1"))
  assertEqual
    "belowMin"
    False
    (isRight (parse protoNumber "" "0"))
  assertEqual
    "max"
    536870911
    (fromRight 0 (parse protoNumber "" "536870911"))
  assertEqual
    "aboveMax"
    False
    (isRight (parse protoNumber "" "536870912"))
  -- 19,000 to 19,999 are reserved for the Protocol Buffers
  assertEqual
    "belowReserved"
    18999
    (fromRight 0 (parse protoNumber "" "18999"))
  assertEqual
    "reservedStart"
    False
    (isRight (parse protoNumber "" "19000"))
  assertEqual
    "inReserved"
    False
    (isRight (parse protoNumber "" "19123"))
  assertEqual
    "reservedEnd"
    False
    (isRight (parse protoNumber "" "19999"))
  assertEqual
    "aboveReserved"
    20000
    (fromRight 0 (parse protoNumber "" "20000"))
  assertEqual
    "wayAboveMax"
    False
    (isRight (parse protoNumber "" "99999999999999999999999"))

testProtoName :: Test
testProtoName = TestCase $ do
  assertEqual
    "not a name"
    False
    (isRight (parse protoName "" "-1"))
  assertEqual
    "Uppercase"
    "TEST"
    (fromRight "Default" (parse protoName "" "TEST"))
  assertEqual
    "UpperCamelCase"
    "TestTest"
    (fromRight "Default" (parse protoName "" "TestTest"))
  assertEqual
    "leading underscore"
    "_test_1"
    (fromRight "Default" (parse protoName "" "_test_1"))

testProtoFullName :: Test
testProtoFullName = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse protoFullName "" ""))
  assertEqual
    "single"
    "Foo"
    (fromRight "Default" (parse protoFullName "" "Foo"))
  assertEqual
    "qualified"
    "google.protobuf.Timestamp"
    (fromRight "Default" (parse protoFullName "" "google.protobuf.Timestamp"))
  assertEqual
    "fully qualified"
    ".google.protobuf.Any"
    (fromRight "Default" (parse protoFullName "" ".google.protobuf.Any"))
  assertEqual
    "trailing dot"
    "Foo"
    (fromRight "Default" (parse protoFullName "" "Foo."))

testSclarType :: Test
testSclarType = TestCase $ do
  assertEqual
    "int32"
    (IntType Int32)
    (fromRight BoolType (parse parseScalarType "" "int32"))
  assertEqual
    "double"
    (FloatType Double)
    (fromRight BoolType (parse parseScalarType "" "double"))
  assertEqual
    "string"
    StringType
    (fromRight BoolType (parse parseScalarType "" "string"))
  assertEqual
    "bytes"
    BytesType
    (fromRight StringType (parse parseScalarType "" "bytes"))
  assertEqual
    "bool"
    BoolType
    (fromRight StringType (parse parseScalarType "" "bool"))
  assertEqual
    "float"
    (FloatType Float)
    (fromRight BoolType (parse parseScalarType "" "float"))
  assertEqual
    "every int type"
    [ IntType Int32,
      IntType Int64,
      IntType UInt32,
      IntType UInt64,
      IntType SInt32,
      IntType SInt64,
      IntType Fixed32,
      IntType Fixed64,
      IntType SFixed32,
      IntType SFixed64
    ]
    ( map
        (fromRight BoolType . parse parseScalarType "")
        [ "int32",
          "int64",
          "uint32",
          "uint64",
          "sint32",
          "sint64",
          "fixed32",
          "fixed64",
          "sfixed32",
          "sfixed64"
        ]
    )

testDataType :: Test
testDataType = TestCase $ do
  assertEqual
    "scalar"
    (Scalar (IntType Int32))
    (fromRight (Compound "Default") (parse parseDataType "" "int32"))
  assertEqual
    "keyword prefix"
    (Compound "int32Value")
    (fromRight (Compound "Default") (parse parseDataType "" "int32Value"))
  assertEqual
    "keyword prefix with underscore"
    (Compound "bool_flag")
    (fromRight (Compound "Default") (parse parseDataType "" "bool_flag"))
  assertEqual
    "qualified"
    (Compound "google.protobuf.Timestamp")
    (fromRight (Compound "Default") (parse parseDataType "" "google.protobuf.Timestamp"))

defaulTestMap :: DataType
defaulTestMap = Map (StringKey "") (MapName "")

testMap :: Test
testMap = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseMap "" ""))
  assertEqual
    "keyword only"
    False
    (isRight (parse parseMap "" "map"))
  assertEqual
    "Simple"
    (Map (StringKey "string") (MapName "V"))
    (fromRight defaulTestMap (parse parseMap "" "map<string,V>"))
  assertEqual
    "Simple"
    (Map (IntKey Int32) (MapName "V"))
    (fromRight defaulTestMap (parse parseMap "" "map<int32,V>"))
  assertEqual
    "spaces"
    (Map (StringKey "string") (MapName "V"))
    (fromRight defaulTestMap (parse parseMap "" "map < string , V >"))
  assertEqual
    "long int key"
    (Map (IntKey SInt64) (MapName "V"))
    (fromRight defaulTestMap (parse parseMap "" "map<sint64,V>"))
  assertEqual
    "qualified value"
    (Map (StringKey "string") (MapName "google.protobuf.Any"))
    (fromRight defaulTestMap (parse parseMap "" "map<string, google.protobuf.Any>"))
  assertEqual
    "bool key"
    (Map BoolKey (MapName "V"))
    (fromRight defaulTestMap (parse parseMap "" "map<bool,V>"))
  assertEqual
    "invalid keys"
    [False, False, False, False]
    (map (isRight . parse parseMap "") ["map<T,V>", "map<float,V>", "map<double,V>", "map<bytes,V>"])
  assertEqual
    "not a map"
    False
    (isRight (parse parseMap "" "mapping<T,V>"))

testCustomName :: Test
testCustomName = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseCustomName "" ""))
  assertEqual
    "no name"
    False
    (isRight (parse parseCustomName "" "()"))
  assertEqual
    "Simple"
    "(foo)"
    (fromRight "" (parse parseCustomName "" "(foo)"))
