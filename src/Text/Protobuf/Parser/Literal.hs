module Text.Protobuf.Parser.Literal
  ( parseInt,
    parseFloat,
    parseString,
    protoName,
    keyword,
    notInWord,
  )
where

import Control.Monad (void)
import Data.Char (chr, digitToInt, isAlpha, isAlphaNum, isAscii)
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces')

nameChar :: Parser Char
nameChar =
  satisfy (\c -> isAscii c && (isAlphaNum c || c == '_')) <?> "letter, digit or '_'"

-- | Succeeds only at the end of a name, keyword or number
notInWord :: Parser ()
notInWord = notFollowedBy nameChar

keyword :: String -> Parser String
keyword s = try (string s <* notInWord)

-- TODO: rename parseName
protoName :: Parser String
protoName =
  (:)
    <$> (satisfy (\c -> isAscii c && (isAlpha c || c == '_')) <?> "name")
    <*> many nameChar

-- | Unsigned decimal, hexadecimal (0x) or octal (leading 0) integer
parseInt :: Parser Integer
parseInt = (hexInt <|> octInt <|> decInt) <* notInWord
  where
    hexInt = try (char '0' *> oneOf "xX") *> (fromDigits 16 <$> many1 hexDigit)
    octInt = char '0' *> (fromDigits 8 <$> many octDigit)
    decInt = read <$> many1 digit

-- | Unsigned number with a decimal point and/or an exponent
parseFloat :: Parser Double
parseFloat = (startsWithDigit <|> startsWithPoint) <* notInWord
  where
    startsWithDigit = do
      whole <- many1 digit
      (point >>= \fraction -> build whole fraction <$> option "" expo)
        <|> (build whole "" <$> expo)
    startsWithPoint =
      build "" <$> (char '.' *> many1 digit) <*> option "" expo
    point = char '.' *> many digit
    expo = do
      void (oneOf "eE")
      sign <- option "" (("-" <$ char '-') <|> ("" <$ char '+'))
      (("e" ++ sign) ++) <$> many1 digit
    build whole fraction e = read ('0' : whole ++ "." ++ fraction ++ "0" ++ e)

fromDigits :: Integer -> String -> Integer
fromDigits base = foldl (\n d -> n * base + toInteger (digitToInt d)) 0

-- | One or more adjacent string literals, which are concatenated.
--
-- Octal and hex escapes denote bytes, each is returned as a single 'Char'.
parseString :: Parser String
parseString = concat <$> many1 (literal <* spaces') <?> "string"
  where
    literal = quoted '"' <|> quoted '\''
    quoted q = char q *> manyTill (stringChar q) (char q)
    stringChar q = (char '\\' *> escape) <|> noneOf [q, '\\', '\n']

escape :: Parser Char
escape =
  choice [value <$ char c | (c, value) <- simple]
    <|> (oneOf "xX" *> (upTo 2 hexDigit >>= code 16))
    <|> (char 'u' *> (count 4 hexDigit >>= code 16))
    <|> (char 'U' *> (count 8 hexDigit >>= code 16))
    <|> (upTo 3 octDigit >>= code 8)
    <?> "escape sequence"
  where
    simple = zip "abfnrtv\\'\"?" "\a\b\f\n\r\t\v\\'\"?"
    code base digits
      | n <= 0x10FFFF = return (chr (fromInteger n))
      | otherwise = fail "Code point out of range"
      where
        n = fromDigits base digits

upTo :: Int -> Parser a -> Parser [a]
upTo n p = (:) <$> p <*> rest (n - 1)
  where
    rest 0 = return []
    rest k = option [] ((:) <$> p <*> rest (k - 1))
