module E2E.Files (allTests) where

import Data.List (isInfixOf)
import Prettyprinter (Pretty (pretty), defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import Test.HUnit
import Text.Protobuf.Parser
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "fileTest" testFiles,
    TestLabel "prettyPrint" testPrettyPrint
  ]

parseFile :: FilePath -> IO Protobuf
parseFile fileNameWithoutExtension = do
  result <- parseProtoFile ("test/E2E/protofiles/" ++ fileNameWithoutExtension ++ ".proto")
  either (assertFailure . show) return result

assertProtoFile :: FilePath -> Protobuf -> Assertion
assertProtoFile fileNameWithoutExtension expected = do
  p <- parseFile fileNameWithoutExtension
  assertEqual fileNameWithoutExtension expected p

testPrettyPrint :: Test
testPrettyPrint = TestCase $ do
  p <- parseFile "map"
  let rendered = renderString (layoutPretty defaultLayoutOptions (pretty p))
  assertBool
    ("map field rendered on one line in:\n" ++ rendered)
    ("map<string, Value> values = 1" `isInfixOf` rendered)

testFiles :: Test
testFiles = TestCase $ do
  assertProtoFile
    "map"
    ( emptyProtobuf
        { syntax = Just Proto3,
          messages =
            [ Message
                "Test"
                [ ImplicitMessageField
                    (Map (StringKey "string") (MapName "Value"))
                    "values"
                    1
                    [],
                  ImplicitMessageField
                    (Map (IntKey SInt64) (MapName "string"))
                    "by_id"
                    2
                    [],
                  ImplicitMessageField (Scalar BoolType) "active" 3 [],
                  ImplicitMessageField
                    (Compound "google.protobuf.Timestamp")
                    "created"
                    4
                    [],
                  ImplicitMessageField (Compound "int32Value") "wrapped" 5 []
                ]
            ]
        }
    )
  assertProtoFile
    "1"
    ( Protobuf
        { syntax = Nothing,
          package = Nothing,
          imports = ["foo.proto"],
          options = [],
          enums = [],
          messages =
            [ Message
                "SearchRequest"
                [ ImplicitMessageField
                    (Scalar (IntType Int32))
                    "page_number"
                    2
                    [],
                  ImplicitMessageField
                    (Scalar (FloatType Double))
                    "results_per_page"
                    3
                    []
                ]
            ],
          services = []
        }
    )
  assertProtoFile
    "2"
    ( Protobuf
        { syntax = Nothing,
          package = Just "foobar",
          imports = ["foo.proto", "bar.proto"],
          options = [],
          enums = [],
          messages =
            [ Message
                "SearchRequest"
                [ ImplicitMessageField
                    (Scalar (IntType Int32))
                    "page_number"
                    2
                    [],
                  ImplicitMessageField
                    (Scalar (FloatType Double))
                    "results_per_page"
                    3
                    []
                ],
              Message
                "SearchResponse"
                [ ImplicitMessageField
                    (Scalar StringType)
                    "name"
                    1
                    []
                ]
            ],
          services = []
        }
    )
  assertProtoFile
    "enum"
    ( Protobuf
        { syntax = Just Proto3,
          package = Nothing,
          imports = [],
          options = [],
          enums =
            [ Text.Protobuf.Types.Enum
                "Data"
                [ EnumOption (Option "allow_alias" (BoolValue True)),
                  EnumReserved
                    ( ReservedEnumNumbers
                        [ 2,
                          15,
                          9,
                          10,
                          11,
                          4294967294,
                          4294967295
                        ]
                    ),
                  EnumValue "DATA_UNSPECIFIED" 0 [],
                  EnumValue
                    "DATA_SEARCH"
                    1
                    [FieldOption "deprecated" (BoolValue True)],
                  EnumValue
                    "DATA_DISPLAY"
                    2
                    [FieldOption "(string_name)" (StringValue "display_value")]
                ]
            ],
          messages = [],
          services = []
        }
    )
