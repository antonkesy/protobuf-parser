module Unit.Text.Protobuf.Parser.Option (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Option
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "import" testImport,
    TestLabel "field option" testFieldOption,
    TestLabel "values" testValues,
    TestLabel "invalid values" testInvalidValues,
    TestLabel "names" testNames
  ]

testOption :: Option
testOption = Option "test" (StringValue "fail")

testImport :: Test
testImport = TestCase $ do
  assertEqual
    "empty"
    False
    ( isRight
        ( parse parseOption "" ""
        )
    )
  assertEqual
    "java_package"
    (Option "java_package" (StringValue "de.test"))
    ( fromRight
        testOption
        ( parse parseOption "" "option java_package = \"de.test\";"
        )
    )
  assertEqual
    "bool option"
    (Option "cc_enable_arenas" (BoolValue True))
    ( fromRight
        testOption
        ( parse parseOption "" "option cc_enable_arenas = true;"
        )
    )
  assertEqual
    "compund option"
    (Option "optimize_for" (CompoundValue "SPEED"))
    ( fromRight
        testOption
        (parse parseOption "" "option optimize_for = SPEED;")
    )
  assertEqual
    "allow alias"
    (Option "allow_alias" (BoolValue True))
    ( fromRight
        testOption
        (parse parseOption "" "option allow_alias = true;")
    )
  assertEqual
    "no space around ="
    (Option "java_package" (StringValue "de.test"))
    ( fromRight
        testOption
        (parse parseOption "" "option java_package=\"de.test\";")
    )
  assertEqual
    "custom option name"
    (Option "(my.custom_option)" (BoolValue True))
    ( fromRight
        testOption
        (parse parseOption "" "option (my.custom_option) = true;")
    )

testDefaultFieldOption :: [FieldOption]
testDefaultFieldOption = [FieldOption "test" (StringValue "fail")]

testFieldOption :: Test
testFieldOption = TestCase $ do
  assertEqual
    "empty"
    False
    ( isRight
        (parse parseFieldOption "" "")
    )
  assertEqual
    "missing content"
    False
    (isRight (parse parseFieldOption "" "[]"))
  assertEqual
    "single bool option"
    [FieldOption "deprecated" (BoolValue True)]
    ( fromRight
        testDefaultFieldOption
        ( parse parseFieldOption "" "[deprecated = true]"
        )
    )
  assertEqual
    "multi bool option"
    [ FieldOption "deprecated" (BoolValue True),
      FieldOption "other" (BoolValue False)
    ]
    ( fromRight
        testDefaultFieldOption
        ( parse parseFieldOption "" "[deprecated = true, other = false]"
        )
    )

assertOption :: String -> Option -> Assertion
assertOption input expected =
  either (assertFailure . show) (assertEqual input expected) (parse parseOption "" input)

testValues :: Test
testValues =
  TestList
    [ TestLabel input . TestCase $ assertOption ("option a = " ++ input ++ ";") (Option "a" expected)
      | (input, expected) <-
          [ ("0", IntValue 0),
            ("42", IntValue 42),
            ("-42", IntValue (-42)),
            ("- 42", IntValue (-42)),
            ("+42", IntValue 42),
            ("0xfF", IntValue 255),
            ("-0X10", IntValue (-16)),
            ("017", IntValue 15),
            ("18446744073709551615", IntValue 18446744073709551615),
            ("1.5", FloatValue 1.5),
            ("-1.5", FloatValue (-1.5)),
            ("1.", FloatValue 1),
            (".5", FloatValue 0.5),
            ("1e3", FloatValue 1000),
            ("1.5E-3", FloatValue 0.0015),
            ("2.e+2", FloatValue 200),
            ("-inf", FloatValue (-(1 / 0))),
            ("inf", CompoundValue "inf"),
            ("SPEED", CompoundValue "SPEED"),
            ("trueish", CompoundValue "trueish"),
            ("foo.BAR", CompoundValue "foo.BAR"),
            ("''", StringValue ""),
            ("'a\"b'", StringValue "a\"b"),
            ("\"a'b\"", StringValue "a'b"),
            ("\"a\" 'b' /* c */\n\"d\"", StringValue "abd"),
            ("\"\\a\\b\\f\\n\\r\\t\\v\\\\\\'\\\"\\?\"", StringValue "\a\b\f\n\r\t\v\\'\"?"),
            ("\"\\101\\x41\\x414\\7\"", StringValue "AAA4\7"),
            ("\"\\u00e9\\U0001F600\"", StringValue "\233\128512"),
            ("{}", MessageValue []),
            ("{ b: 1 }", MessageValue [MessageValueField "b" (IntValue 1)]),
            ( "{ b: 1, c: 'x' 'y'; d: true e: -inf }",
              MessageValue
                [ MessageValueField "b" (IntValue 1),
                  MessageValueField "c" (StringValue "xy"),
                  MessageValueField "d" (BoolValue True),
                  MessageValueField "e" (FloatValue (-(1 / 0)))
                ]
            ),
            ("{ b { } }", MessageValue [MessageValueField "b" (MessageValue [])]),
            ("{ b: < > }", MessageValue [MessageValueField "b" (MessageValue [])]),
            ("{ b: [] }", MessageValue [MessageValueField "b" (ListValue [])]),
            ( "{ b: [1, -2] }",
              MessageValue [MessageValueField "b" (ListValue [IntValue 1, IntValue (-2)])]
            ),
            ( "{ b [{}, < >] }",
              MessageValue [MessageValueField "b" (ListValue [MessageValue [], MessageValue []])]
            ),
            ( "{ [foo.bar]: 1 [type.googleapis.com/a.B] { } }",
              MessageValue
                [ MessageValueField "[foo.bar]" (IntValue 1),
                  MessageValueField "[type.googleapis.com/a.B]" (MessageValue [])
                ]
            )
          ]
    ]

testInvalidValues :: Test
testInvalidValues =
  TestList
    [ TestLabel input . TestCase $
        assertEqual input False (isRight (parse parseOption "" ("option a = " ++ input ++ ";")))
      | input <-
          [ "-",
            "--1",
            "-foo",
            "08",
            "0x",
            "1a",
            "1.5f",
            "1e",
            ".",
            "\"a",
            "\"a'",
            "\"a\nb\"",
            "\"\\q\"",
            "\"\\xg\"",
            "\"\\u12\"",
            "\"\\U00110000\"",
            "< >",
            "[1]",
            "{ b 1 }",
            "{ , b: 1 }",
            "{ b: 1,, c: 1 }",
            "{ b: [1,] }",
            "{ b [1] }",
            "{ b: +1 }",
            "{ b < } }"
          ]
    ]

testNames :: Test
testNames = TestCase $ do
  assertOption "option (foo).bar.baz = 1;" (Option "(foo).bar.baz" (IntValue 1))
  assertOption "option (.foo.bar) = 1;" (Option "(.foo.bar)" (IntValue 1))
  assertOption "option ( foo ) . (bar) = 1;" (Option "(foo).(bar)" (IntValue 1))
  assertOption "option foo.bar = 1;" (Option "foo.bar" (IntValue 1))
  assertEqual
    "field option with message value"
    (Right [FieldOption "(a).b" (MessageValue [MessageValueField "c" (IntValue 1)]), FieldOption "d" (FloatValue 1.5)])
    (either (Left . show) Right (parse parseFieldOption "" "[(a).b = { c: 1 }, d = 1.5]"))
