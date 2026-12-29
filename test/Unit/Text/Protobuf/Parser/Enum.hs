module Unit.Text.Protobuf.Parser.Enum (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Enum
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "parseEnumFieldParser" testEnumFieldParser,
    TestLabel "enumParser" testEnumParser,
    TestLabel "reservedEnumNumbers" testReservedEnumNumbers,
    TestLabel "fieldNumbers" testEnumFieldNumbers
  ]

testReservedEnumNumbers :: Test
testReservedEnumNumbers = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse (reservedNumbers enumNumber enumNumberRange) "" ""))
  assertEqual
    "single"
    [ReservedRange 0 0]
    (fromRight [] (parse (reservedNumbers enumNumber enumNumberRange) "" "0"))
  assertEqual
    "range"
    [ReservedRange 0 2]
    (fromRight [] (parse (reservedNumbers enumNumber enumNumberRange) "" "0 to 2"))

emptyDefault :: EnumField
emptyDefault = EnumValue "TestDefault" 0 []

testEnumFieldParser :: Test
testEnumFieldParser = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseEnumField "" ""))
  assertEqual
    "enumEntry"
    (EnumValue "TEST" 0 [])
    (fromRight emptyDefault (parse parseEnumField "" "TEST = 0;"))
  assertEqual
    "enumEntry"
    (EnumValue "MORE" 1 [])
    (fromRight emptyDefault (parse parseEnumField "" "MORE = 1;"))
  assertEqual
    "enumEntry"
    (EnumValue "UNDER_SCORE" 42 [])
    (fromRight emptyDefault (parse parseEnumField "" "UNDER_SCORE = 42;"))
  -- reserved number --
  assertEqual
    "empytReserved"
    False
    (isRight (parse parseEnumField "" "reserved"))
  assertEqual
    "outOfRangeSingleReserved"
    False
    (isRight (parse parseEnumField "" "reserved -2147483649;"))
  assertEqual
    "min is not a keyword"
    False
    (isRight (parse parseEnumField "" "reserved min to 3;"))
  assertEqual
    "negativeReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange (-5) (-3), ReservedRange (-1) 1]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved -5 to -3, -1 to 1;"))
  assertEqual
    "descendingNegativeReserved"
    False
    (isRight (parse parseEnumField "" "reserved -3 to -5;"))
  assertEqual
    "negativeValue"
    (EnumValue "NEGATIVE" (-1) [FieldOption "deprecated" (BoolValue True)])
    (fromRight emptyDefault (parse parseEnumField "" "NEGATIVE = -1 [deprecated = true];"))
  assertEqual
    "multiReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 1 1, ReservedRange 2 2]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 1, 2;"))
  assertEqual
    "multiReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 1 1, ReservedRange 3 3, ReservedRange 5 5]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 1, 3, 5;"))
  assertEqual
    "multiReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 1 3]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 1 to 3;"))
  assertEqual
    "multiReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 0 3]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 0 to 3;"))
  assertEqual
    "multiReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 2147483646 2147483647]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 2147483646 to max;"))
  assertEqual
    "singleReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 0 0]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 0;"))
  assertEqual
    "singleReserved"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 1 1]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 1;"))
  assertEqual
    "uneven reserved single numbers before range"
    (EnumReserved (ReservedEnumNumbers [ReservedRange 2 2, ReservedRange 15 15, ReservedRange 9 11, ReservedRange 2147483646 2147483647]))
    (fromRight emptyDefault (parse parseEnumField "" "reserved 2, 15, 9 to 11, 2147483646 to max;"))
  -- reserved name --
  assertEqual
    "emptyReservedName"
    False
    (isRight (parse parseEnumField "" "reserved;"))
  assertEqual
    "singleReservedName"
    (EnumReserved (ReservedEnumNames (ReservedNames ["FOO"])))
    (fromRight emptyDefault (parse parseEnumField "" "reserved \"FOO\";"))
  assertEqual
    "multiReservedName"
    (EnumReserved (ReservedEnumNames (ReservedNames ["FOO", "BAR"])))
    (fromRight emptyDefault (parse parseEnumField "" "reserved \"FOO\", \"BAR\";"))
  -- option --
  assertEqual
    "empty"
    False
    (isRight (parse parseEnumField "" ""))
  assertEqual
    "invalidOption"
    (EnumOption (Option "allow_alias" (BoolValue True)))
    (fromRight emptyDefault (parse parseEnumField "" "option allow_alias = true;"))
  assertEqual
    "invalidOption"
    (EnumOption (Option "allow_alias" (BoolValue False)))
    (fromRight emptyDefault (parse parseEnumField "" "option allow_alias = false;"))

empytDefault :: Text.Protobuf.Types.Enum
empytDefault = Text.Protobuf.Types.Enum "TestDefault" []

exampleEnum :: String
exampleEnum =
  "enum TestEnum {\n\
  \  UNKNOWN = 0;\n\
  \  STARTED = 1;\n\
  \  RUNNING = 1;\n\
  \}\n"

exampleEnumField :: Text.Protobuf.Types.Enum
exampleEnumField =
  Text.Protobuf.Types.Enum
    "TestEnum"
    [ EnumValue "UNKNOWN" 0 [],
      EnumValue "STARTED" 1 [],
      EnumValue "RUNNING" 1 []
    ]

enumFieldOption :: String
enumFieldOption =
  "enum TestEnum {\n\
  \  UNKNOWN = 0;\n\
  \  STARTED = 1 [deprecated = true];\n\
  \  RUNNING = 1 [deprecated = false];\n\
  \}\n"

enumFieldOptionProto :: Text.Protobuf.Types.Enum
enumFieldOptionProto =
  Text.Protobuf.Types.Enum
    "TestEnum"
    [ EnumValue "UNKNOWN" 0 [],
      EnumValue "STARTED" 1 [FieldOption "deprecated" (BoolValue True)],
      EnumValue "RUNNING" 1 [FieldOption "deprecated" (BoolValue False)]
    ]

testEnumParser :: Test
testEnumParser = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseEnum "" ""))
  assertEqual
    "atLeastOneEnumField"
    False
    (isRight (parse parseEnum "" "enum Test{}"))
  assertEqual
    "singleEnum"
    (Text.Protobuf.Types.Enum "Test" [EnumValue "A" 0 []])
    (fromRight empytDefault (parse parseEnum "" "enum Test { A = 0; }"))
  assertEqual
    "multiple"
    exampleEnumField
    (fromRight empytDefault (parse parseEnum "" exampleEnum))
  assertEqual
    "field option"
    enumFieldOptionProto
    (fromRight empytDefault (parse parseEnum "" enumFieldOption))

testEnumFieldNumbers :: Test
testEnumFieldNumbers = TestCase $ do
  assertEqual
    "belowMin"
    False
    (isRight (parse enumNumber "" "-2147483649"))
  assertEqual
    "min"
    (-2147483648)
    (fromRight 1 (parse enumNumber "" "-2147483648"))
  assertEqual
    "zero"
    0
    (fromRight 1 (parse enumNumber "" "0"))
  assertEqual
    "negative"
    (-1)
    (fromRight 1 (parse enumNumber "" "-1"))
  assertEqual
    "space after sign"
    (-1)
    (fromRight 1 (parse enumNumber "" "- 1"))
  assertEqual
    "sign only"
    False
    (isRight (parse enumNumber "" "-"))
  assertEqual
    "double sign"
    False
    (isRight (parse enumNumber "" "--1"))
  assertEqual
    "hex"
    (-16)
    (fromRight 1 (parse enumNumber "" "-0x10"))
  assertEqual
    "octal"
    8
    (fromRight 1 (parse enumNumber "" "010"))
  assertEqual
    "plus sign"
    False
    (isRight (parse enumNumber "" "+1"))
  assertEqual
    "max"
    2147483647
    (fromRight 0 (parse enumNumber "" "2147483647"))
  assertEqual
    "aboveMax"
    False
    (isRight (parse enumNumber "" "2147483648"))
  assertEqual
    "wayAboveMax"
    False
    (isRight (parse enumNumber "" "99999999999999999999999"))
