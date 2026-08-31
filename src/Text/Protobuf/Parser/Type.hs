module Text.Protobuf.Parser.Type
  ( module Text.Protobuf.Parser.Type,
  )
where

import Data.List (intercalate)
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces')
import Text.Protobuf.Types

keyword :: String -> Parser String
keyword s = try (string s <* notFollowedBy (alphaNum <|> char '_'))

-- TODO: rename parseName
protoName :: Parser String
protoName =
  (:)
    <$> (letter <|> char '_')
    <*> many (alphaNum <|> char '_')

protoFullName :: Parser Name
protoFullName =
  (++)
    <$> option "" (string ".")
    <*> (intercalate "." <$> ((:) <$> protoName <*> many (try (char '.' *> protoName))))

fieldNumberMax :: Integer
fieldNumberMax = 536870911

-- TODO: rename parseFieldNumber
protoNumber :: Parser FieldNumber
protoNumber = do
  n <- read <$> many1 digit
  case () of
    -- 19,000 to 19,999 are reserved for the Protocol Buffers
    _ | n >= 19000 && n < 20000 -> fail "number reserved"
    -- FieldNumber  [1..536,870,911]
    _ | n <= 0 || n > fieldNumberMax -> fail "number out of range"
    _ -> return (fromInteger n)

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
                   <|> StringKey <$> protoName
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

-- TODO: replace all
parseString :: Parser String
parseString =
  char '\"'
    *> manyTill anyChar (char '\"')
    <* spaces'

parseCustomName :: Parser String
parseCustomName =
  char '('
    *> ((\x -> "(" ++ x ++ ")") <$> manyTill anyChar (char ')'))
    <* spaces'
