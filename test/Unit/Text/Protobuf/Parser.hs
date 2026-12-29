module Unit.Text.Protobuf.Parser (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Protobuf.Parser
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "text" testText,
    TestLabel "splittedDefinitions" testSplittedDefinitions,
    TestLabel "comments" testComments,
    TestLabel "accepted" testAccepted,
    TestLabel "rejected" testRejected
  ]

defaultTestProto :: Protobuf
defaultTestProto =
  ( Protobuf
      { syntax = Nothing,
        package = Nothing,
        imports = [],
        options = [],
        enums = [],
        messages = [],
        services = []
      }
  )

splitImportText :: String
splitImportText =
  "import \"foo.proto\";\n\
  \package foobar;\n\
  \import \"bar.proto\";"

splitImportProto :: Protobuf
splitImportProto =
  ( Protobuf
      { syntax = Nothing,
        package = Just "foobar",
        imports = ["foo.proto", "bar.proto"],
        options = [],
        enums = [],
        messages = [],
        services = []
      }
  )

splitImportText1 :: String
splitImportText1 =
  "import \"foo.proto\";\n\
  \message B {}\n\
  \import \"bar.proto\";"

splitImportProto1 :: Protobuf
splitImportProto1 =
  ( Protobuf
      { syntax = Nothing,
        package = Nothing,
        imports = ["foo.proto", "bar.proto"],
        options = [],
        enums = [],
        messages = [Message "B" []],
        services = []
      }
  )

multiplePackageText :: String
multiplePackageText =
  "package foo;\n\
  \message B {}\n\
  \package bar;"

testSplittedDefinitions :: Test
testSplittedDefinitions = TestCase $ do
  assertEqual
    "import - package - import"
    splitImportProto
    (fromRight defaultTestProto (parseProtobuf splitImportText))
  assertEqual
    "import - message - import"
    splitImportProto1
    (fromRight defaultTestProto (parseProtobuf splitImportText1))

testText :: Test
testText = TestCase $ do
  assertEqual
    "too many semicolons"
    False
    ( isRight
        ( parseProtobuf
            "import \"foo.proto\";;\n\
            \import \"bar.proto\";"
        )
    )
  assertEqual
    "multiple package"
    False
    (isRight (parseProtobuf multiplePackageText))

textComment :: Protobuf
textComment =
  ( Protobuf
      { syntax = Nothing,
        package = Just "foobar",
        imports = ["foo.proto", "bar.proto"],
        options = [],
        enums = [],
        messages = [],
        services = []
      }
  )

testComment1 :: String
testComment1 =
  "import \"foo.proto\";\n\
  \// comment\n\
  \package foobar;\n\
  \import \"bar.proto\";"

testComment2 :: String
testComment2 =
  "import \"foo.proto\";\n\
  \/* comment */\n\
  \package foobar;\n\
  \import \"bar.proto\";"

testComment3 :: String
testComment3 =
  "import \"foo.proto\";\n\
  \package /* comment */ foobar;\n\
  \import \"bar.proto\";"

testComment4 :: String
testComment4 =
  "import \"foo.proto\";\n\
  \package /* comment \n\n */ foobar;\n\
  \import \"bar.proto\";"

testComments :: Test
testComments = TestCase $ do
  assertEqual
    "whole line 1"
    textComment
    (fromRight defaultTestProto (parseProtobuf testComment1))
  assertEqual
    "whole line 1"
    textComment
    (fromRight defaultTestProto (parseProtobuf testComment2))
  assertEqual
    "in-line"
    textComment
    (fromRight defaultTestProto (parseProtobuf testComment3))
  assertEqual
    "multi in-line"
    textComment
    (fromRight defaultTestProto (parseProtobuf testComment4))

assertParses :: String -> String -> Protobuf -> Assertion
assertParses name input expected =
  either
    (assertFailure . ((name ++ ": ") ++) . show)
    (assertEqual name expected)
    (parseProtobuf input)

testAccepted :: Test
testAccepted = TestCase $ do
  let intField name number = ImplicitMessageField (Scalar (IntType Int32)) name number []
  assertParses "only a comment" "// comment\n" emptyProtobuf
  assertParses
    "comment before syntax"
    "// license\n\nsyntax = \"proto3\";"
    emptyProtobuf {syntax = Just Proto3}
  assertParses
    "comment at end of file without newline"
    "message A {} // comment"
    emptyProtobuf {messages = [Message "A" []]}
  assertParses
    "stars in comments"
    "message A {} /***/ /* a * b **/ message B {}"
    emptyProtobuf {messages = [Message "A" [], Message "B" []]}
  assertParses
    "comment markers inside a string"
    "option java_package = \"a//b/*c*/\";"
    emptyProtobuf {options = [Option "java_package" (StringValue "a//b/*c*/")]}
  assertParses
    "comments between all tokens of a field"
    "message A { int32 /*1*/ a /*2*/ = /*3*/ 1 /*4*/ [ /*5*/ deprecated = true ] /*6*/ ; }"
    emptyProtobuf
      { messages =
          [ Message
              "A"
              [ ImplicitMessageField
                  (Scalar (IntType Int32))
                  "a"
                  1
                  [FieldOption "deprecated" (BoolValue True)]
              ]
          ]
      }
  assertParses
    "windows line endings"
    "syntax = \"proto3\";\r\nmessage A { // comment\r\n  int32 a = 1;\r\n}\r\n"
    emptyProtobuf {syntax = Just Proto3, messages = [Message "A" [intField "a" 1]]}
  assertParses
    "keywords as field names"
    "message A { int32 message = 1; int32 optional = 2; int32 reserved = 3; int32 map = 4; }"
    emptyProtobuf
      { messages =
          [ Message
              "A"
              [ intField "message" 1,
                intField "optional" 2,
                intField "reserved" 3,
                intField "map" 4
              ]
          ]
      }
  assertParses
    "deeply nested messages"
    "message A { message B { message C { int32 a = 1; } } }"
    emptyProtobuf
      { messages =
          [Message "A" [NestedMessage (Message "B" [NestedMessage (Message "C" [intField "a" 1])])]]
      }
  assertParses "empty file" "" emptyProtobuf
  assertParses
    "newline after final syntax"
    "syntax = \"proto3\";\n"
    emptyProtobuf {syntax = Just Proto3}
  assertParses
    "newline after final import"
    "import \"foo.proto\";\n"
    emptyProtobuf {imports = ["foo.proto"]}
  assertParses
    "newline after final option"
    "option java_package = \"foo\";\n"
    emptyProtobuf {options = [Option "java_package" (StringValue "foo")]}
  assertParses
    "newline after final service"
    "service S { rpc Get(A) returns (B); }\n"
    emptyProtobuf {services = [Service "S" [RPC "Get" (RequestType "A") (ReplyType "B") []]]}
  assertParses
    "dot in import directory"
    "import \"v1.2/foo.proto\";"
    emptyProtobuf {imports = ["v1.2/foo.proto"]}
  assertParses
    "dot in import file name"
    "import \"foo.bar.proto\";"
    emptyProtobuf {imports = ["foo.bar.proto"]}
  assertParses
    "message option"
    "message A { option deprecated = true; }"
    emptyProtobuf {messages = [Message "A" [OptionMessageField (Option "deprecated" (BoolValue True))]]}
  assertParses
    "space before ',' in reserved names"
    "message A { reserved \"a\" , \"b\"; }"
    emptyProtobuf {messages = [Message "A" [MessageReserved (ReservedMessageNames (ReservedNames ["a", "b"]))]]}
  assertParses
    "service without rpc"
    "service S {}"
    emptyProtobuf {services = [Service "S" []]}

testRejected :: Test
testRejected =
  TestList
    [ TestLabel name . TestCase $
        either
          (const (return ()))
          (assertFailure . ((name ++ ": unexpectedly parsed to ") ++) . show)
          (parseProtobuf input)
      | (name, input) <-
          [ ("duplicate syntax", "syntax = \"proto3\"; syntax = \"proto3\";"),
            ("proto2", "syntax = \"proto2\";"),
            ("unknown definition", "foo bar;"),
            ("garbage after valid definition", "message A {} foo"),
            ("unclosed message", "message A { int32 a = 1;"),
            ("unclosed enum", "enum A { B = 0;"),
            ("unclosed comment", "message A {} /* comment"),
            ("extra closing brace", "message A {} }"),
            ("missing field type", "message A { a = 1; }"),
            ("missing field number", "message A { int32 a; }"),
            ("missing field separator", "message A { int32 a = 1 int32 b = 2; }"),
            ("field number zero", "message A { int32 a = 0; }"),
            ("reserved field number", "message A { int32 a = 19000; }"),
            ("field name starting with digit", "message A { int32 1a = 1; }"),
            ("repeated map", "message A { repeated map<string, B> a = 1; }"),
            ("empty field options", "message A { int32 a = 1 []; }"),
            ("trailing comma in field options", "message A { int32 a = 1 [b = true,]; }"),
            ("mixed reserved names and numbers", "message A { reserved 1, \"a\"; }"),
            ("rpc without return type", "service S { rpc Get(A); }"),
            ("rpc without request type", "service S { rpc Get() returns (B); }"),
            ("no space after oneof", "message A { oneofx { int32 b = 1; } }"),
            ("integer message option", "message A { option foo = 1; }"),
            ("descending reserved range", "message A { reserved 5 to 3; }"),
            ("descending reserved enum range", "enum A { B = 0; reserved 5 to 3; }")
          ]
    ]
