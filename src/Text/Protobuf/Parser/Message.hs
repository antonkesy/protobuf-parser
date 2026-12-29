module Text.Protobuf.Parser.Message
  ( parseMessage,
    parseMessage',
    parseExtend,
    parseExtend',
  )
where

import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Enum
import Text.Protobuf.Parser.Option
import Text.Protobuf.Parser.Reserved
import Text.Protobuf.Parser.Space (emptyStatements, spaces', spaces1)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

parseMessage' :: Protobuf -> Parser Protobuf
parseMessage' p = do
  x <- parseMessage
  return (Text.Protobuf.Types.merge p emptyProtobuf {messages = [x]})

parseExtend' :: Protobuf -> Parser Protobuf
parseExtend' p = do
  x <- parseExtend
  return (Text.Protobuf.Types.merge p emptyProtobuf {extends = [x]})

parseMessage :: Parser Message
parseMessage =
  Message
    <$> ( spaces'
            *> string "message"
            *> spaces1
            *> protoName
        )
    <*> ( spaces'
            *> char '{'
            *> spaces'
            *> emptyStatements
            *> many (parseMessageField <* spaces' <* emptyStatements)
            <* char '}'
            <* spaces'
        )

-- | Extension of another message, in proto3 only used to define custom options
parseExtend :: Parser Extend
parseExtend =
  Extend
    <$> (spaces' *> keyword "extend" *> spaces' *> protoFullName)
    <*> ( spaces'
            *> char '{'
            *> spaces'
            *> many1 (extendField <* spaces')
            <* char '}'
            <* spaces'
        )
  where
    extendField =
      try (field ImplicitMessageField (notStatement *> parseDataType))
        <|> try optionalField
        <|> try repeatedField

parseMessageField :: Parser MessageField
parseMessageField =
  try (field ImplicitMessageField (notStatement *> (try parseMap <|> parseDataType)))
    <|> try optionalField
    <|> try repeatedField
    <|> try reservedField
    <|> try oneofField
    <|> (OptionMessageField <$> try parseOption)
    <|> (EnumMessageField <$> try parseEnum)
    <|> (ExtendMessageField <$> try parseExtend)
    <|> (NestedMessage <$> try parseMessage)
  where
    reservedField =
      MessageReserved
        <$> (keyword "reserved" *> spaces' *> reservedValues <* spaces' <* char ';')
    reservedValues =
      (ReservedMessageNames <$> reservedNames)
        <|> ( ReservedMessageNumbers
                <$> reservedNumbers protoNumberInRange fieldNumberRange
            )
    oneofField =
      OneOfMessageField
        <$> (keyword "oneof" *> spaces1 *> protoName)
        <*> (spaces' *> char '{' *> spaces' *> oneofElements <* char '}')
    -- options may surround the fields, but at least one field is required
    oneofElements =
      (\before first rest -> before ++ first : rest)
        <$> many oneofOption
        <*> oneofElement
        <*> many (oneofOption <|> oneofElement)
    oneofOption = OptionMessageField <$> try parseOption <* spaces'
    oneofElement =
      try (field ImplicitMessageField (notStatement *> parseDataType)) <* spaces'

type FieldConstructor =
  DataType -> Name -> FieldNumber -> [FieldOption] -> MessageField

-- | Common part of all fields, starting at the type
field :: FieldConstructor -> Parser DataType -> Parser MessageField
field constructor dataType =
  constructor
    <$> dataType
    <*> (spaces' *> protoName)
    <*> (spaces' *> char '=' *> spaces' *> protoNumber)
    <*> (try parseFieldOption <|> return [])
    <* spaces'
    <* char ';'

optionalField :: Parser MessageField
optionalField =
  field OptionalMessageField (keyword "optional" *> spaces' *> parseDataType)

repeatedField :: Parser MessageField
repeatedField =
  field RepeatedMessageField (keyword "repeated" *> spaces' *> parseDataType)

-- | These keywords always start a statement or label, never a type name
notStatement :: Parser ()
notStatement =
  notFollowedBy
    ( choice
        ( map
            keyword
            [ "message",
              "enum",
              "extend",
              "extensions",
              "option",
              "oneof",
              "reserved",
              "optional",
              "repeated",
              "required"
            ]
        )
    )

fieldNumberRange :: Parser FieldNumber
fieldNumberRange =
  protoNumberInRange
    <|> (fromInteger fieldNumberMax <$ keyword "max")
