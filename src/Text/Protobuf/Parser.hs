module Text.Protobuf.Parser
  ( parseProtobuf,
    parseProtoFile,
  )
where

import Control.Applicative ((<|>))
import Text.Parsec hiding ((<|>))
import Text.Parsec.String
import Text.Protobuf.Parser.Enum
import Text.Protobuf.Parser.Import
import Text.Protobuf.Parser.Message
import Text.Protobuf.Parser.Option
import Text.Protobuf.Parser.Package
import Text.Protobuf.Parser.Service
import Text.Protobuf.Parser.Space (emptyStatements, spaces')
import Text.Protobuf.Parser.Syntax
import Text.Protobuf.Types

parseProtobuf :: String -> Either ParseError Protobuf
parseProtobuf = parse protoValue ""

parseProtoFile :: FilePath -> IO (Either ParseError Protobuf)
parseProtoFile filePath = do
  contents <- readFile filePath
  return (parse protoValue filePath contents)

protoValue :: Parser Protobuf
protoValue = protoValue' emptyProtobuf

-- | Parses all remaining definitions.
--
-- The argument only holds what is needed to check the next definition: the
-- syntax and package so far, and the previous definition. Merging from the end
-- keeps the run time linear, as every definition is prepended to the rest.
protoValue' :: Protobuf -> Parser Protobuf
protoValue' previous =
  spaces' *> emptyStatements *> ((eof >> return emptyProtobuf) <|> (definition >>= continue))
  where
    continue new =
      Text.Protobuf.Types.merge new
        <$> protoValue'
          new
            { syntax = syntax new <|> syntax previous,
              package = package new <|> package previous
            }
    definition =
      try (onlyPackage <$> parsePackage' previous)
        <|> try (parseImport' emptyProtobuf)
        <|> try (parseEnum' emptyProtobuf)
        <|> try (parseMessage' emptyProtobuf)
        <|> try (parseExtend' emptyProtobuf)
        <|> try (parseOption' emptyProtobuf)
        <|> try (parseSyntax' previous)
        <|> try (parseService' emptyProtobuf)
    onlyPackage p = emptyProtobuf {package = package p}
