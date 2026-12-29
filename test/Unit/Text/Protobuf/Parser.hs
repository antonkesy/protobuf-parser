module Unit.Text.Protobuf.Parser (allTests) where

import Data.Either (fromRight, isRight)
import System.Timeout (timeout)
import Test.HUnit
import Text.Protobuf.Parser
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "text" testText,
    TestLabel "splittedDefinitions" testSplittedDefinitions,
    TestLabel "comments" testComments,
    TestLabel "accepted" testAccepted,
    TestLabel "rejected" testRejected,
    TestLabel "many definitions" testManyDefinitions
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
        extends = [],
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
        imports = [Import DefaultImport "foo.proto", Import DefaultImport "bar.proto"],
        options = [],
        enums = [],
        messages = [],
        extends = [],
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
        imports = [Import DefaultImport "foo.proto", Import DefaultImport "bar.proto"],
        options = [],
        enums = [],
        messages = [Message "B" []],
        extends = [],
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
    "multiple package"
    False
    (isRight (parseProtobuf multiplePackageText))

textComment :: Protobuf
textComment =
  ( Protobuf
      { syntax = Nothing,
        package = Just "foobar",
        imports = [Import DefaultImport "foo.proto", Import DefaultImport "bar.proto"],
        options = [],
        enums = [],
        messages = [],
        extends = [],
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
    emptyProtobuf {imports = [Import DefaultImport "foo.proto"]}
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
    emptyProtobuf {imports = [Import DefaultImport "v1.2/foo.proto"]}
  assertParses
    "dot in import file name"
    "import \"foo.bar.proto\";"
    emptyProtobuf {imports = [Import DefaultImport "foo.bar.proto"]}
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
  assertParses
    "empty statements"
    ";; import \"a.proto\";; enum E { ; A = 0;; }; message M { ; int32 a = 1;; };\n\
    \service S { ; rpc Get(A) returns (B) { ; option a = true;; }; };"
    emptyProtobuf
      { imports = [Import DefaultImport "a.proto"],
        enums = [Text.Protobuf.Types.Enum "E" [EnumValue "A" 0 []]],
        messages = [Message "M" [intField "a" 1]],
        services =
          [Service "S" [RPC "Get" (RequestType "A") (ReplyType "B") [Option "a" (BoolValue True)]]]
      }
  assertParses
    "syntax in single quotes"
    "syntax = 'proto3';"
    emptyProtobuf {syntax = Just Proto3}
  assertParses
    "nested extend"
    "message A { extend B { int32 a = 1; } }"
    emptyProtobuf {messages = [Message "A" [ExtendMessageField (Extend "B" [intField "a" 1])]]}
  assertParses
    "spaces around range separators"
    "message A { reserved 1 to 3 , 5 , 19500; }"
    emptyProtobuf {messages = [Message "A" [MessageReserved (ReservedMessageNumbers [ReservedRange 1 3, ReservedRange 5 5, ReservedRange 19500 19500])]]}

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
            ("syntax after another definition", "message A {} syntax = \"proto3\";"),
            ("syntax after package", "package a; syntax = \"proto3\";"),
            ("duplicate syntax with definitions between", "syntax = \"proto3\"; message A {} syntax = \"proto3\";"),
            ("duplicate package", "package a; package a;"),
            ("duplicate package with definitions between", "package a; message A {} enum E { B = 0; } package b;"),
            ("option without name", "option () = 1;"),
            ("option without value", "option a = ;"),
            ("unclosed message value", "option a = { b: 1;"),
            ("option as field type", "message A { option a = 1 [b = true]; }"),
            ("reserved as field type", "message A { reserved a = 1; }"),
            ("required field", "message A { required int32 a = 1; }"),
            ("optional map", "message A { optional map<string, B> a = 1; }"),
            ("message as map key", "message A { map<B, B> a = 1; }"),
            ("empty oneof", "message A { oneof a {} }"),
            ("oneof with only options", "message A { oneof a { option b = true; } }"),
            ("optional in oneof", "message A { oneof a { optional int32 b = 1; } }"),
            ("repeated in oneof", "message A { oneof a { repeated int32 b = 1; } }"),
            ("map in oneof", "message A { oneof a { map<string, B> b = 1; } }"),
            ("empty extend", "extend A {}"),
            ("map in extend", "extend A { map<string, B> b = 1; }"),
            ("min in reserved range", "message A { reserved min to 3; }"),
            ("max as single reserved number", "message A { reserved max; }"),
            ("reserved number without spaces", "message A { reserved 1to3; }"),
            ("reserved zero", "message A { reserved 0; }"),
            ("invalid octal field number", "message A { int32 a = 08; }"),
            ("non ascii name", "message A { int32 \228 = 1; }"),
            ("stream without type", "service S { rpc Get(stream) returns (B); }"),
            ("descending reserved range", "message A { reserved 5 to 3; }"),
            ("descending reserved enum range", "enum A { B = 0; reserved 5 to 3; }")
          ]
    ]

-- Runs into the timeout if the run time is quadratic, otherwise takes about a second
testManyDefinitions :: Test
testManyDefinitions = TestCase $ do
  let names = ["M" ++ show n | n <- [1 .. 50000 :: Int]]
      input = "syntax = \"proto3\"; package a;" ++ concat ["message " ++ n ++ " {}" | n <- names]
      expected =
        emptyProtobuf
          { syntax = Just Proto3,
            package = Just "a",
            messages = [Message n [] | n <- names]
          }
  result <- timeout 30000000 (return $! either (const False) (== expected) (parseProtobuf input))
  assertEqual "all definitions in order, in time" (Just True) result
