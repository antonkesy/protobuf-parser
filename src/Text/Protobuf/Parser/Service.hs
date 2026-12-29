module Text.Protobuf.Parser.Service (parseService, parseService') where

import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Option
import Text.Protobuf.Parser.Space (spaces', spaces1)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

parseService' :: Protobuf -> Parser Protobuf
parseService' p = do
  x <- parseService
  return
    ( Text.Protobuf.Types.merge
        p
        ( Protobuf
            { syntax = Nothing,
              package = Nothing,
              imports = [],
              options = [],
              enums = [],
              messages = [],
              services = [x]
            }
        )
    )

parseService :: Parser Service
parseService =
  Service
    <$> ( spaces'
            *> string "service"
            *> spaces1
            *> protoName
        )
    <*> ( spaces'
            *> char '{'
            *> spaces'
            *> many (try parseServiceField)
            <* spaces'
            <* char '}'
        )

parseServiceField :: Parser ServiceField
parseServiceField =
  try (ServiceOption <$> parseOption <* spaces')
    <|> parseRPC

parseRPC :: Parser ServiceField
parseRPC =
  RPC
    <$> (spaces' *> string "rpc" *> spaces1 *> protoName)
    <*> ( spaces'
            *> char '('
            *> spaces'
            *> (try requestStream <|> request)
            <* spaces'
            <* char ')'
        )
    <*> ( spaces'
            *> string "returns"
            *> spaces'
            *> char '('
            *> spaces'
            *> (try replyStream <|> reply)
            <* spaces'
            <* char ')'
        )
    <*> (spaces' *> body <* spaces')
  where
    body =
      ([] <$ char ';')
        <|> (char '{' *> many (try parseOption) <* spaces' <* char '}')
    request = RequestType <$> protoFullName
    requestStream =
      string "stream"
        *> spaces1
        *> (RequestTypeStream <$> protoFullName)
    reply = ReplyType <$> protoFullName
    replyStream =
      string "stream"
        *> spaces1
        *> (ReplyTypeStream <$> protoFullName)
