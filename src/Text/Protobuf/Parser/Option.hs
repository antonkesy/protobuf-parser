module Text.Protobuf.Parser.Option (parseOption, parseOption', parseFieldOption) where

import Data.List (intercalate)
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Literal (parseFloat, parseInt)
import Text.Protobuf.Parser.Space (spaces', spaces1)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

parseOption' :: Protobuf -> Parser Protobuf
parseOption' p = do
  opt <- parseOption
  return (Text.Protobuf.Types.merge p emptyProtobuf {options = [opt]})

parseOption :: Parser Option
parseOption =
  Option
    <$> (spaces' *> string "option" *> spaces1 *> parseOptionName)
    <*> (assignedValue <* char ';')

parseFieldOption :: Parser [FieldOption]
parseFieldOption =
  spaces'
    *> char '['
    *> ((spaces' *> fieldOption) `sepBy1` char ',')
    <* char ']'
  where
    fieldOption = FieldOption <$> parseOptionName <*> assignedValue

assignedValue :: Parser OptionValue
assignedValue = spaces' *> char '=' *> spaces' *> constant <* spaces'

constant :: Parser OptionValue
constant =
  messageValue '{' '}'
    <|> (char '+' *> spaces' *> number id)
    <|> scalarValue

-- | Values allowed both as option value and inside of message values
scalarValue :: Parser OptionValue
scalarValue =
  (StringValue <$> parseString)
    <|> (char '-' *> spaces' *> (number negateValue <|> negativeSpecial))
    <|> number id
    <|> (BoolValue <$> parseBool)
    <|> (CompoundValue <$> protoQualifiedName)
  where
    negativeSpecial =
      (FloatValue (-(1 / 0)) <$ keyword "inf")
        <|> (FloatValue (0 / 0) <$ keyword "nan")
    negateValue (IntValue n) = IntValue (negate n)
    negateValue (FloatValue n) = FloatValue (negate n)
    negateValue v = v

number :: (OptionValue -> OptionValue) -> Parser OptionValue
number sign =
  sign <$> ((FloatValue <$> try parseFloat) <|> (IntValue <$> parseInt))

-- | Message in text format, e.g. { name: "foo" inner { ids: [1, 2] } }
messageValue :: Char -> Char -> Parser OptionValue
messageValue open close =
  MessageValue
    <$> (char open *> spaces' *> many (field <* separator) <* char close)
  where
    separator = spaces' *> optional (oneOf ",;" *> spaces')
    field = do
      name <- (protoName <|> extensionName) <* spaces'
      value <-
        (char ':' *> spaces' *> (nested <|> list (nested <|> scalarValue) <|> scalarValue))
          <|> nested
          <|> list nested
      return (MessageValueField name value)
    nested = messageValue '{' '}' <|> messageValue '<' '>'
    list item =
      ListValue
        <$> ( char '['
                *> spaces'
                *> ((item <* spaces') `sepBy` (char ',' *> spaces'))
                <* char ']'
            )
    extensionName =
      (\parts -> "[" ++ intercalate "/" parts ++ "]")
        <$> ( char '['
                *> spaces'
                *> ((protoQualifiedName <* spaces') `sepBy1` (char '/' *> spaces'))
                <* char ']'
            )
