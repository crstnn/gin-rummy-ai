-- | A small parser, for players to read their memory back with.
module Parser (Parser, parse, satisfy, is, digit, (|||), many1, sepBy) where

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Functor Parser where
  fmap f p = p >>= pure . f

instance Applicative Parser where
  pure a = Parser (\s -> Just (a, s))
  pf <*> p = pf >>= (<$> p)

instance Monad Parser where
  p >>= f = Parser (\s -> parse p s >>= \(a, rest) -> parse (f a) rest)

satisfy :: (Char -> Bool) -> Parser Char
satisfy ok = Parser next
  where next (c : cs) | ok c = Just (c, cs)
        next _ = Nothing

is :: Char -> Parser Char
is = satisfy . (==)

digit :: Parser Char
digit = satisfy (`elem` ['0' .. '9'])

(|||) :: Parser a -> Parser a -> Parser a
p ||| q = Parser (\s -> maybe (parse q s) Just (parse p s))

many1 :: Parser a -> Parser [a]
many1 p = (:) <$> p <*> (many1 p ||| pure [])

sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sep = ((:) <$> p <*> (many1 (sep >> p) ||| pure [])) ||| pure []
