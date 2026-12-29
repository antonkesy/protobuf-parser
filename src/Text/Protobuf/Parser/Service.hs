module Text.Protobuf.Parser.Service (parseService, parseService') where

import Text.Parsec
import Text.Parsec.String
import Text.Protobuf.Parser.Option
import Text.Protobuf.Parser.Space (emptyStatements, spaces', spaces1)
import Text.Protobuf.Parser.Type
import Text.Protobuf.Types

parseService' :: Protobuf -> Parser Protobuf
parseService' p = do
  x <- parseService
  return (Text.Protobuf.Types.merge p emptyProtobuf {services = [x]})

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
            *> emptyStatements
            *> many (try parseServiceField <* emptyStatements)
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
            *> (requestStream <|> request)
            <* spaces'
            <* char ')'
        )
    <*> ( spaces'
            *> string "returns"
            *> spaces'
            *> char '('
            *> spaces'
            *> (replyStream <|> reply)
            <* spaces'
            <* char ')'
        )
    <*> (spaces' *> body <* spaces')
  where
    body =
      ([] <$ char ';')
        <|> ( char '{'
                *> spaces'
                *> emptyStatements
                *> many (try parseOption <* spaces' <* emptyStatements)
                <* char '}'
            )
    request = RequestType <$> protoFullName
    requestStream =
      keyword "stream"
        *> spaces'
        *> (RequestTypeStream <$> protoFullName)
    reply = ReplyType <$> protoFullName
    replyStream =
      keyword "stream"
        *> spaces'
        *> (ReplyTypeStream <$> protoFullName)
