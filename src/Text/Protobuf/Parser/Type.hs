module Text.Protobuf.Parser.Type
  ( module Text.Protobuf.Parser.Type,
    keyword,
    parseString,
    protoName,
  )
where

import Data.List (intercalate)
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Literal
import Text.Protobuf.Parser.Space (spaces')
import Text.Protobuf.Types

-- | Parts separated by '.', optionally surrounded by spaces
dotted :: Parser String -> Parser Name
dotted part =
  intercalate "."
    <$> ((:) <$> part <*> many (try (spaces' *> char '.' *> spaces' *> part)))

-- | Name with optional qualifiers, but without a leading '.'
protoQualifiedName :: Parser Name
protoQualifiedName = dotted protoName

protoFullName :: Parser Name
protoFullName =
  (++)
    <$> option "" (string "." <* spaces')
    <*> protoQualifiedName

fieldNumberMax :: Integer
fieldNumberMax = 536870911

-- | Any number in the valid range [1..536,870,911]
protoNumberInRange :: Parser FieldNumber
protoNumberInRange = do
  n <- parseInt
  if n <= 0 || n > fieldNumberMax
    then fail "number out of range"
    else return (fromInteger n)

-- TODO: rename parseFieldNumber
protoNumber :: Parser FieldNumber
protoNumber = do
  n <- protoNumberInRange
  -- 19,000 to 19,999 are reserved for the Protocol Buffers
  if n >= 19000 && n < 20000
    then fail "number reserved"
    else return n

parseIntType :: Parser IntType
parseIntType =
  (keyword "int32" >> return Int32)
    <|> (keyword "int64" >> return Int64)
    <|> (keyword "uint32" >> return UInt32)
    <|> (keyword "uint64" >> return UInt64)
    <|> (keyword "sint32" >> return SInt32)
    <|> (keyword "sint64" >> return SInt64)
    <|> (keyword "fixed32" >> return Fixed32)
    <|> (keyword "fixed64" >> return Fixed64)
    <|> (keyword "sfixed32" >> return SFixed32)
    <|> (keyword "sfixed64" >> return SFixed64)

parseScalarType :: Parser ScalarType
parseScalarType =
  (IntType <$> parseIntType)
    <|> (keyword "double" >> return (FloatType Double))
    <|> (keyword "float" >> return (FloatType Float))
    <|> (keyword "string" >> return StringType)
    <|> (keyword "bytes" >> return BytesType)
    <|> (keyword "bool" >> return BoolType)

parseMap :: Parser DataType
parseMap =
  Map
    <$> ( keyword "map"
            *> spaces'
            *> char '<'
            *> spaces'
            *> ( IntKey
                   <$> parseIntType
                   <|> BoolKey <$ keyword "bool"
                   <|> StringKey <$> keyword "string"
               )
        )
    <*> ( spaces'
            *> char ','
            *> spaces'
            *> (MapName <$> protoFullName)
            <* spaces'
            <* char '>'
            <* spaces'
        )

parseDataType :: Parser DataType
parseDataType =
  Scalar
    <$> parseScalarType
    <|> Compound
      <$> protoFullName

parseBool :: Parser Bool
parseBool =
  (keyword "true" >> return True)
    <|> (keyword "false" >> return False)
    <?> "Expected true or false"

parseCustomName :: Parser String
parseCustomName =
  char '('
    *> ((\x -> "(" ++ x ++ ")") <$> (spaces' *> protoFullName <* spaces' <* char ')'))

-- | Option name, e.g. deprecated or (custom.option).field
parseOptionName :: Parser Name
parseOptionName = dotted (protoName <|> parseCustomName)
