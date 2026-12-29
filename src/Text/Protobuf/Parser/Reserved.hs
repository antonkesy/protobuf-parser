module Text.Protobuf.Parser.Reserved
  ( module Text.Protobuf.Parser.Reserved,
  )
where

import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces')
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

reservedNames :: Parser ReservedNames
reservedNames =
  ReservedNames <$> ((spaces' *> name) `sepBy1` char ',')
  where
    name = do
      s <- parseString
      case parse (protoName <* eof) "" s of
        Right _ -> return s
        Left _ -> fail "Reserved name is not a valid name"

-- | Takes the parser for a single number and for the end of a range
reservedNumbers :: (Ord a) => Parser a -> Parser a -> Parser [ReservedRange a]
reservedNumbers single rangeEnd =
  numbers `sepBy1` char ','
  where
    numbers = do
      l <- spaces' *> single <* spaces'
      option (ReservedRange l l) (range l) <* spaces'
    range l = do
      r <- keyword "to" *> spaces' *> rangeEnd
      if l <= r
        then return (ReservedRange l r)
        else fail "Range start is greater than its end"
