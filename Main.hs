module Main where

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

jsonValue :: Parser JsonValue
jsonValue = undefined

main :: IO ()
main = undefined
