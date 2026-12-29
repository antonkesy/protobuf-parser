module Text.Protobuf.Parser.Syntax (parseSyntax, parseSyntax') where

import qualified Data.Maybe
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces')
import Text.Protobuf.Parser.Type (parseString)
import Text.Protobuf.Types

parseSyntax' :: Protobuf -> Parser Protobuf
parseSyntax' p = do
  syn <- parseSyntax
  if Data.Maybe.isJust (syntax p)
    then unexpected ": There can only be one syntax definition per file"
    else
      if p /= emptyProtobuf
        then unexpected ": The syntax definition has to be the first statement"
        else case syn of
          Proto2 -> fail "Proto2 is not supported"
          Proto3 -> return emptyProtobuf {syntax = Just syn}

parseSyntax :: Parser Syntax
parseSyntax =
  spaces'
    *> string "syntax"
    *> spaces'
    *> char '='
    *> spaces'
    *> version
    <* char ';'
  where
    version = do
      v <- parseString
      case v of
        "proto2" -> return Proto2
        "proto3" -> return Proto3
        _ -> fail ("Unknown syntax: " ++ v)
