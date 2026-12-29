module Unit.Text.Protobuf.Types (allTests) where

import Control.Exception (ErrorCall, evaluate, try)
import Prettyprinter (Pretty (pretty), defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import Test.HUnit
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "merge" testMerge,
    TestLabel "merge conflicts" testMergeConflicts,
    TestLabel "pretty" testPretty
  ]

protoA :: Protobuf
protoA =
  emptyProtobuf
    { syntax = Just Proto3,
      imports = ["a.proto"],
      options = [Option "a" (BoolValue True)],
      enums = [Text.Protobuf.Types.Enum "EA" [EnumValue "A" 0 []]],
      messages = [Message "MA" []],
      services = [Service "SA" []]
    }

protoB :: Protobuf
protoB =
  emptyProtobuf
    { package = Just "b",
      imports = ["b.proto"],
      options = [Option "b" (BoolValue False)],
      enums = [Text.Protobuf.Types.Enum "EB" [EnumValue "B" 0 []]],
      messages = [Message "MB" []],
      services = [Service "SB" []]
    }

testMerge :: Test
testMerge = TestCase $ do
  assertEqual "left identity" protoA (merge emptyProtobuf protoA)
  assertEqual "right identity" protoA (merge protoA emptyProtobuf)
  assertEqual "merge' of nothing" emptyProtobuf (merge' [])
  assertEqual "merge' folds merge" (merge protoA protoB) (merge' [protoA, protoB])
  assertEqual
    "keeps every definition in order"
    ( Protobuf
        { syntax = Just Proto3,
          package = Just "b",
          imports = ["a.proto", "b.proto"],
          options = [Option "a" (BoolValue True), Option "b" (BoolValue False)],
          enums =
            [ Text.Protobuf.Types.Enum "EA" [EnumValue "A" 0 []],
              Text.Protobuf.Types.Enum "EB" [EnumValue "B" 0 []]
            ],
          messages = [Message "MA" [], Message "MB" []],
          services = [Service "SA" [], Service "SB" []]
        }
    )
    (merge protoA protoB)
  assertEqual "same syntax" (Just Proto3) (syntax (merge protoA protoA))

assertThrows :: String -> Maybe a -> Assertion
assertThrows name value = do
  result <- try (evaluate value)
  case result of
    Left e -> const (return ()) (e :: ErrorCall)
    Right _ -> assertFailure (name ++ ": expected an error")

testMergeConflicts :: Test
testMergeConflicts = TestCase $ do
  assertThrows
    "packages"
    (package (merge protoB emptyProtobuf {package = Just "c"}))
  assertThrows
    "syntax"
    (syntax (merge protoA emptyProtobuf {syntax = Just Proto2}))

render :: (Pretty a) => a -> String
render = renderString . layoutPretty defaultLayoutOptions . pretty

testPretty :: Test
testPretty = TestCase $ do
  assertEqual
    "field"
    "int32 foo = 1"
    (render (ImplicitMessageField (Scalar (IntType Int32)) "foo" 1 []))
  assertEqual
    "optional field"
    "optional string foo = 2"
    (render (OptionalMessageField (Scalar StringType) "foo" 2 []))
  assertEqual
    "repeated field"
    "repeated a.B foo = 3"
    (render (RepeatedMessageField (Compound "a.B") "foo" 3 []))
  assertEqual
    "map field"
    "map<sint64, V> foo = 4"
    (render (ImplicitMessageField (Map (IntKey SInt64) (MapName "V")) "foo" 4 []))
  assertEqual
    "field options"
    "bool foo = 5 [deprecated = True, name = \"bar\"]"
    ( render
        ( ImplicitMessageField
            (Scalar BoolType)
            "foo"
            5
            [ FieldOption "deprecated" (BoolValue True),
              FieldOption "name" (StringValue "bar")
            ]
        )
    )
  assertEqual
    "oneof"
    "oneof foo {\n  bytes a = 1\n  double b = 2\n}"
    ( render
        ( OneOfMessageField
            "foo"
            [ ImplicitMessageField (Scalar BytesType) "a" 1 [],
              ImplicitMessageField (Scalar (FloatType Double)) "b" 2 []
            ]
        )
    )
  assertEqual
    "negative enum value"
    "A = -1 [b = True]"
    (render (EnumValue "A" (-1) [FieldOption "b" (BoolValue True)]))
  assertEqual
    "rpc without options"
    "rpc Get (\nA\n) returns B"
    (render (RPC "Get" (RequestType "A") (ReplyType "B") []))
  assertEqual
    "service with options"
    "service S {\n  a = True\n  rpc Get (\n  A\n  ) returns B {\n    b = C\n  }\n}"
    ( render
        ( Service
            "S"
            [ ServiceOption (Option "a" (BoolValue True)),
              RPC "Get" (RequestType "A") (ReplyType "B") [Option "b" (CompoundValue "C")]
            ]
        )
    )
