module Text.Protobuf.Parser.Package (parsePackage, parsePackage') where

import qualified Data.Maybe
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces', spaces1)
import Text.Protobuf.Parser.Type (protoQualifiedName)
import Text.Protobuf.Types

parsePackage' :: Protobuf -> Parser Protobuf
parsePackage' p = do
  package' <- parsePackage
  if Data.Maybe.isJust (package p)
    then unexpected ": There can only be one package definition per file"
    else return (Text.Protobuf.Types.merge p emptyProtobuf {package = Just package'})

parsePackage :: Parser Package
parsePackage = do
  spaces'
    *> string "package"
    *> spaces1
    *> protoQualifiedName
    <* spaces'
    <* char ';'
    <* spaces'
