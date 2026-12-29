module Unit.Text.Protobuf.Parser.Service (allTests) where

import Data.Either (fromRight, isRight)
import Test.HUnit
import Text.Parsec (parse)
import Text.Protobuf.Parser.Service
import Text.Protobuf.Types

allTests :: [Test]
allTests =
  [ TestLabel "simple" testSimple
  ]

failMessage :: Service
failMessage = Service "FAIL" []

simpleServiceText :: String
simpleServiceText =
  "service SearchService {\n\
  \  rpc Search(SearchRequest) returns (SearchResponse) {}\n\
  \}"

simpleService :: Service
simpleService =
  Service
    "SearchService"
    [ RPC
        "Search"
        (RequestType "SearchRequest")
        (ReplyType "SearchResponse")
        []
    ]

multipleServiceText :: String
multipleServiceText =
  "service Multiple {\n\
  \  rpc Search(Foo) returns (Bar) {}\n\
  \  rpc Search1(Bar) returns (Foo) {}\n\
  \}"

multipleService :: Service
multipleService =
  Service
    "Multiple"
    [ RPC
        "Search"
        (RequestType "Foo")
        (ReplyType "Bar")
        [],
      RPC
        "Search1"
        (RequestType "Bar")
        (ReplyType "Foo")
        []
    ]

streamRequestServiceText :: String
streamRequestServiceText =
  "service Multiple {\n\
  \  rpc Search(stream Foo) returns (Bar) {}\n\
  \}"

streamRequestService :: Service
streamRequestService =
  Service
    "Multiple"
    [ RPC
        "Search"
        (RequestTypeStream "Foo")
        (ReplyType "Bar")
        []
    ]

streamReplyServiceText :: String
streamReplyServiceText =
  "service Multiple {\n\
  \  rpc Search(Foo) returns (stream Bar) {}\n\
  \}"

streamReplyService :: Service
streamReplyService =
  Service
    "Multiple"
    [ RPC
        "Search"
        (RequestType "Foo")
        (ReplyTypeStream "Bar")
        []
    ]

semicolonServiceText :: String
semicolonServiceText =
  "service Multiple {\n\
  \  rpc Search(google.protobuf.Empty) returns (Bar);\n\
  \  rpc Other(Foo) returns (Bar) {}\n\
  \}"

semicolonService :: Service
semicolonService =
  Service
    "Multiple"
    [ RPC
        "Search"
        (RequestType "google.protobuf.Empty")
        (ReplyType "Bar")
        [],
      RPC
        "Other"
        (RequestType "Foo")
        (ReplyType "Bar")
        []
    ]

optionServiceText :: String
optionServiceText =
  "service S {\n\
  \  option deprecated = true;\n\
  \  rpc Get(A) returns (B) {\n\
  \    // comment\n\
  \    option deprecated = true;\n\
  \    option (my.level) = HIGH; // comment\n\
  \  }\n\
  \  option (my.owner) = \"me\";\n\
  \  rpc Set(A) returns (stream B);\n\
  \}"

optionService :: Service
optionService =
  Service
    "S"
    [ ServiceOption (Option "deprecated" (BoolValue True)),
      RPC
        "Get"
        (RequestType "A")
        (ReplyType "B")
        [ Option "deprecated" (BoolValue True),
          Option "(my.level)" (CompoundValue "HIGH")
        ],
      ServiceOption (Option "(my.owner)" (StringValue "me")),
      RPC "Set" (RequestType "A") (ReplyTypeStream "B") []
    ]

testSimple :: Test
testSimple = TestCase $ do
  assertEqual
    "empty"
    False
    (isRight (parse parseService "" ""))
  assertEqual
    "keyword only"
    False
    (isRight (parse parseService "" "message"))
  assertEqual
    "missing name"
    False
    (isRight (parse parseService "" "message {}"))
  assertEqual
    "emptyMessage"
    simpleService
    (fromRight failMessage (parse parseService "" simpleServiceText))
  assertEqual
    "multiple"
    multipleService
    (fromRight failMessage (parse parseService "" multipleServiceText))
  assertEqual
    "stream request"
    streamRequestService
    (fromRight failMessage (parse parseService "" streamRequestServiceText))
  assertEqual
    "stream reply"
    streamReplyService
    (fromRight failMessage (parse parseService "" streamReplyServiceText))
  assertEqual
    "semicolon rpc and qualified types"
    semicolonService
    (fromRight failMessage (parse parseService "" semicolonServiceText))
  assertEqual
    "service and rpc options"
    optionService
    (fromRight failMessage (parse parseService "" optionServiceText))
  assertEqual
    "only options"
    (Service "S" [ServiceOption (Option "deprecated" (BoolValue True))])
    (fromRight failMessage (parse parseService "" "service S { option deprecated = true; }"))
  assertEqual
    "rpc option without ';'"
    False
    (isRight (parse parseService "" "service S { rpc Get(A) returns (B) { option a = true } }"))
  assertEqual
    "field in rpc body"
    False
    (isRight (parse parseService "" "service S { rpc Get(A) returns (B) { int32 a = 1; } }"))
  assertEqual
    "field in service"
    False
    (isRight (parse parseService "" "service S { int32 a = 1; }"))
  assertEqual
    "missing rpc body"
    False
    (isRight (parse parseService "" "service S {\n  rpc Search(Foo) returns (Bar)\n}"))
