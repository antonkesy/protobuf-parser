module Text.Protobuf.Parser.Enum
  ( parseEnum,
    parseEnum',
    parseEnumField,
    enumNumber,
    enumNumberRange,
    protoName,
    reservedNumbers,
  )
where

import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Literal (parseInt)
import Text.Protobuf.Parser.Option
import Text.Protobuf.Parser.Reserved
import Text.Protobuf.Parser.Space (emptyStatements, spaces', spaces1)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

parseEnum' :: Protobuf -> Parser Protobuf
parseEnum' p = do
  x <- parseEnum
  return (Text.Protobuf.Types.merge p emptyProtobuf {enums = [x]})

parseEnum :: Parser Text.Protobuf.Types.Enum
parseEnum =
  Text.Protobuf.Types.Enum
    <$> ( spaces'
            *> string "enum"
            *> spaces1
            *> name
        )
    <*> ( spaces'
            *> char '{'
            *> spaces'
            *> emptyStatements
            *> fields
            <* char '}'
            <* spaces'
        )
  where
    name = protoName
    fields = many1 (try parseEnumField <* spaces' <* emptyStatements)

parseEnumField :: Parser EnumField
parseEnumField =
  spaces'
    *> ( try
           ( reservedField
               <* spaces'
               <* char ';'
           )
           <|> try optionField
           <|> try
             ( valueField
                 <* spaces'
                 <* char ';'
             )
       )
  where
    fieldName = spaces' *> protoName
    fieldNumber = spaces' *> char '=' *> spaces' *> enumNumber
    reservedValues =
      try (ReservedEnumNames <$> reservedNames)
        <|> try
          ( ReservedEnumNumbers
              <$> reservedNumbers enumNumber enumNumberRange
          )
    valueField =
      EnumValue
        <$> fieldName
        <*> fieldNumber
        <*> (try parseFieldOption <|> return [])
    optionField = EnumOption <$> parseOption
    reservedField =
      EnumReserved
        <$> ( keyword "reserved"
                *> spaces'
                *> reservedValues
            )

enumNumber :: Parser EnumNumber
enumNumber =
  do
    sign <- option id (negate <$ (char '-' *> spaces'))
    n <- sign <$> parseInt
    if n >= toInteger (minBound :: EnumNumber) && n <= toInteger (maxBound :: EnumNumber)
      then return (fromInteger n)
      else fail "Number not in valid range"

enumNumberRange :: Parser EnumNumber
enumNumberRange =
  enumNumber
    <|> (maxBound <$ keyword "max")
