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
    TestLabel "chat" testChat,
    TestLabel "library" testLibrary,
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
                          2147483646,
                          2147483647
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

testChat :: Test
testChat = TestCase $ do
  assertProtoFile
    "chat"
    ( emptyProtobuf
        { syntax = Just Proto3,
          package = Just "chat",
          options =
            [ Option "java_package" (StringValue "de.antonkesy.chat"),
              Option "java_outer_classname" (StringValue "Chat")
            ],
          messages =
            [ Message "ChatRequest" [field (Compound "ChatMessage") "message" 1],
              Message "ChatResponse" [field (Compound "ChatMessage") "message" 1],
              Message
                "ChatMessage"
                [ OneOfMessageField
                    "message"
                    [ field (Compound "UserMessage") "userMessage" 1,
                      field (Compound "JoinMessage") "joinMessage" 2,
                      field (Compound "ExitMessage") "exitMessage" 3
                    ]
                ],
              Message "JoinMessage" [field (Scalar StringType) "username" 1],
              Message "ExitMessage" [field (Scalar StringType) "username" 1],
              Message
                "UserMessage"
                [ field (Scalar StringType) "username" 1,
                  field (Scalar StringType) "rawMessage" 2
                ]
            ],
          services =
            [ Service
                "ChatService"
                [RPC "Chat" (RequestTypeStream "ChatRequest") (ReplyTypeStream "ChatResponse") []]
            ]
        }
    )

testLibrary :: Test
testLibrary = TestCase $ do
  assertProtoFile
    "library"
    ( Protobuf
        { syntax = Just Proto3,
          package = Just "example.library.v1",
          imports =
            [ "google/protobuf/empty.proto",
              "google/protobuf/timestamp.proto"
            ],
          options =
            [ Option "java_package" (StringValue "com.example.library"),
              Option "java_multiple_files" (BoolValue True),
              Option "optimize_for" (CompoundValue "SPEED")
            ],
          enums =
            [ Text.Protobuf.Types.Enum
                "Genre"
                [ EnumReserved (ReservedEnumNumbers [5, 7, 8, 9]),
                  EnumReserved (ReservedEnumNames (ReservedNames ["GENRE_OLD", "GENRE_OLDER"])),
                  EnumValue "GENRE_UNSPECIFIED" 0 [],
                  EnumValue "GENRE_INVALID" (-1) [],
                  EnumValue "GENRE_FICTION" 1 [FieldOption "deprecated" (BoolValue True)]
                ]
            ],
          messages =
            [ Message "GetBookRequest" [field (Scalar StringType) "id" 1],
              Message
                "Book"
                [ MessageReserved (ReservedMessageNumbers [2, 15, 9, 10, 11]),
                  MessageReserved (ReservedMessageNames (ReservedNames ["foo", "bar"])),
                  EnumMessageField
                    (Text.Protobuf.Types.Enum "State" [EnumValue "STATE_UNSPECIFIED" 0 []]),
                  NestedMessage
                    ( Message
                        "Author"
                        [ field (Scalar StringType) "name" 1,
                          OptionalMessageField (Scalar (IntType Int32)) "age" 2 []
                        ]
                    ),
                  ImplicitMessageField
                    (Scalar StringType)
                    "id"
                    1
                    [ FieldOption "deprecated" (BoolValue True),
                      FieldOption "json_name" (StringValue "bookId")
                    ],
                  RepeatedMessageField (Compound "Author") "authors" 3 [],
                  field (Map (IntKey Int64) (MapName "Author")) "by_id" 4,
                  field (Compound "State") "state" 5,
                  OneOfMessageField
                    "source"
                    [ field (Scalar BytesType) "raw" 6,
                      field (Scalar StringType) "url" 7
                    ],
                  field (Compound "google.protobuf.Timestamp") "created" 536870911
                ]
            ],
          services =
            [ Service
                "Library"
                [ ServiceOption (Option "deprecated" (BoolValue True)),
                  RPC "GetBook" (RequestType "GetBookRequest") (ReplyType "Book") [],
                  RPC
                    "Watch"
                    (RequestType "google.protobuf.Empty")
                    (ReplyTypeStream "Book")
                    [Option "idempotency_level" (CompoundValue "NO_SIDE_EFFECTS")],
                  RPC "Upload" (RequestTypeStream "Book") (ReplyType ".google.protobuf.Empty") []
                ]
            ]
        }
    )

field :: DataType -> Name -> FieldNumber -> MessageField
field dataType name number = ImplicitMessageField dataType name number []
