module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative
import Data.Char (isUpper, isAlphaNum)

import Lambda
import Code

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Functor Parser where
    fmap f (Parser p) = Parser $ \s -> do
        (x, s') <- p s
        return (f x, s')

instance Applicative Parser where
    pure x = Parser $ \s -> Just (x, s)
    (Parser pf) <*> (Parser px) = Parser $ \s -> do
        (f, s') <- pf s
        (x, s'') <- px s'
        return (f x, s'')

instance Monad Parser where
    return = pure
    (Parser p) >>= f = Parser $ \s -> do
        (x, s') <- p s
        parse (f x) s'

instance Alternative Parser where
    empty = Parser $ const Nothing
    (Parser p1) <|> (Parser p2) = Parser $ \s -> p1 s <|> p2 s

char :: Char -> Parser Char
char c = Parser $ \s -> case s of
    (x:xs) | x == c -> Just (c, xs)
    _ -> Nothing

pos :: (Char -> Bool) -> Parser Char
pos p = Parser $ \s -> case s of
    (x:xs) | p x -> Just (x, xs)
    _ -> Nothing

spanP :: (Char -> Bool) -> Parser String
spanP p = some (pos p)

ws :: Parser String
ws = many (pos (== ' '))

token :: Parser a -> Parser a
token p = ws *> p <* ws

symbol :: Char -> Parser Char
symbol c = token (char c)

varP :: Parser Lambda
varP = do
    s <- token (spanP isAlphaNum)
    if any isUpper s then empty else return $ Var s

macroP :: Parser Lambda
macroP = do
    s <- token (spanP isAlphaNum)
    if any isUpper s then return $ Macro s else empty

absP :: Parser Lambda
absP = do
    symbol '\\' <|> symbol 'λ'
    v <- token (spanP (\c -> c `elem` (['a'..'z'] ++ ['0'..'9'])))
    symbol '.'
    e <- lambdaP
    return $ Abs v e

atomP :: Parser Lambda
atomP = varP <|> macroP <|> absP <|> (symbol '(' *> lambdaP <* symbol ')')

lambdaP :: Parser Lambda
lambdaP = foldl1 App <$> some atomP

-- 2.1. / 3.2.
parseLambda :: String -> Lambda
parseLambda s = case parse lambdaP s of
    Just (l, "") -> l
    _ -> error "Parse error"

-- 3.3.
lineP :: Parser Line
lineP = bindingP <|> evalP
  where
    bindingP = do
        m <- token (spanP (\c -> c `elem` ['A'..'Z']))
        symbol '='
        l <- lambdaP
        return $ Binding m l
    evalP = Eval <$> lambdaP

parseLine :: String -> Either String Line
parseLine s = case parse lineP s of
    Just (l, "") -> Right l
    _ -> Left "Parse error"
