module Main where

import Control.Applicative
import Data.Char
import Data.Text.Internal.Read (IParser (runP))
import Distribution.Fields (parseFailure)
import GHC.Read (readField)

data JsonValue
  = JsonNull
  | JsonBool Bool
  | JsonNumber Int
  | JsonString String
  | JsonArray [JsonValue]
  | JsonObject [(String, JsonValue)]
  deriving (Show, Eq)

newtype Parser a = Parser
  {runParser :: String -> Maybe (String, a)}

instance Functor Parser where
  fmap f (Parser p) =
    Parser $ \input -> do
      (input', x) <- p input
      Just (input', f x)

instance Applicative Parser where
  pure x = Parser $ \input -> Just (input, x)
  (Parser p1) <*> (Parser p2) = Parser $ \input -> do
    (input', f) <- p1 input
    (input'', a) <- p2 input'
    Just (input'', f a)

instance Alternative Parser where
  empty = Parser $ \_ -> Nothing
  (Parser p1) <|> (Parser p2) = Parser $ \input ->
    p1 input <|> p2 input

charP :: Char -> Parser Char
charP x = Parser f
  where
    f (y : ys)
      | y == x = Just (ys, x)
      | otherwise = Nothing
    f [] = Nothing

--  >>> sequenceA [Just 1, Just 2, Just 3]
-- Just [1,2,3]
--  >>> sequenceA [Just 1, Just 2, Just 3, Nothing]
-- Nothing

stringP :: String -> Parser String
stringP input = sequenceA $ map charP input

-- >>> :t sequenceA $ map charP "null"
-- sequenceA $ map charP "null" :: Parser [Char]

-- >>> :t stringP "null"
-- stringP "null" :: Parser String
-- >>> runParser (stringP "null") "nullable"
-- Just ("able","null")

jsonNull :: Parser JsonValue
jsonNull = (\_ -> JsonNull) <$> stringP "null"

--- >>> runParser jsonNull "null"
-- Just ("",JsonNull)

jsonBool :: Parser JsonValue
jsonBool = f <$> (stringP "true" <|> stringP "false")
  where
    f "true" = JsonBool True
    f "false" = JsonBool False
    f _ = undefined

-- >>> runParser jsonBool "true"
-- Just ("",JsonBool True)
-- >>> runParser jsonBool "saddsa"
-- Nothing

-- >>> runParser (jsonBool <|> jsonNull) "null"
-- Just ("",JsonNull)
-- >>> runParser (jsonBool <|> jsonNull) "true"
-- Just ("",JsonBool True)
--
spanP :: (Char -> Bool) -> Parser String
spanP f = Parser $ \input ->
  let (token, rest) = span f input
   in Just (rest, token)

notNull :: Parser [a] -> Parser [a]
notNull (Parser p) =
  Parser $ \input -> do
    (input', xs) <- p input
    if null xs
      then Nothing
      else Just (input', xs)

--- >>> runParser (spanP isDigit) "298348Hello"
-- Just ("Hello","298348")

jsonNumber :: Parser JsonValue
jsonNumber = f <$> notNull (spanP isDigit)
  where
    f ds = JsonNumber $ read ds

-- >>> runParser jsonNumber "23232nelo"
-- Just ("nelo",JsonNumber 23232)
--
stringLiteral :: Parser String
stringLiteral = charP '"' *> spanP (/= '"') <* charP '"'

jsonString :: Parser JsonValue
jsonString = JsonString <$> stringLiteral

ws :: Parser String
ws = spanP isSpace

sepBy :: Parser a -> Parser b -> Parser [b]
sepBy sep element = (:) <$> element <*> many (sep *> element) <|> pure []

jsonArray :: Parser JsonValue
jsonArray =
  JsonArray
    <$> ( charP '['
            *> ws
            *> elements
            <* ws
            <* charP ']'
        )
  where
    elements = sepBy (ws *> charP ',' <* ws) jsonValue

-- >>> runParser jsonArray ("[true,false,true,null,123,\"string\"]")
-- Just ("",JsonArray [JsonBool True,JsonBool False,JsonBool True,JsonNull,JsonNumber 123,JsonString "string"])

jsonObject :: Parser JsonValue
jsonObject =
  JsonObject <$> (charP '{' *> ws *> sepBy (ws *> charP ',' <* ws) pair <* ws <* charP '}')
  where
    pair =
      (\key _ value -> (key, value))
        <$> stringLiteral
        <*> (ws *> charP ':' <* ws)
        <*> jsonValue

jsonValue :: Parser JsonValue
jsonValue = jsonNull <|> jsonBool <|> jsonNumber <|> jsonString <|> jsonArray <|> jsonObject

--- >>> runParser jsonObject "{\"name\" : 2}"
-- Just ("",JsonObject [("name",JsonNumber 2)])

parseFile :: FilePath -> Parser a -> IO (Maybe a)
parseFile fileName parser =
  do
    input <- readFile fileName
    return (snd <$> runParser parser input)

--- >>> parseFile "./sir.json" jsonValue
-- Just (JsonObject [("null_value",JsonNull),("true_value",JsonBool True),("false_value",JsonBool False),("number",JsonNumber 42),("string",JsonString "hello"),("array",JsonArray [JsonNumber 1,JsonNumber 2,JsonNumber 3]),("nested_object",JsonObject [("key",JsonString "value")]),("mixed_array",JsonArray [JsonBool True,JsonNull,JsonNumber 123,JsonString "text"]),("deep",JsonObject [("a",JsonObject [("b",JsonArray [JsonNumber 1,JsonArray [JsonNumber 2,JsonNumber 3]])])])])

main :: IO ()
main = undefined
