module Text.Protobuf.Parser.Import (parseImport, parseImport') where

import Data.List (isSuffixOf)
import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Space (spaces')
import Text.Protobuf.Parser.Type (keyword, parseString)
import Text.Protobuf.Types

parseImport' :: Protobuf -> Parser Protobuf
parseImport' p = do
  imp <- parseImport
  return (Text.Protobuf.Types.merge p emptyProtobuf {imports = [imp]})

pathExtension :: String
pathExtension = ".proto"

parseImport :: Parser Import
parseImport =
  Import
    <$> (spaces' *> keyword "import" *> spaces' *> importType <* spaces')
    <*> path
    <* char ';'
  where
    importType =
      (PublicImport <$ keyword "public")
        <|> (WeakImport <$ keyword "weak")
        <|> return DefaultImport
    path = do
      p <- parseString
      if pathExtension `isSuffixOf` p
        then return p
        else fail ("Import path has to end with " ++ pathExtension)
