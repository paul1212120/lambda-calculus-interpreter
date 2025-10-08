module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative
import Data.Char (isLetter)
import Lambda
import Binding

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Monad Parser where
    mp >>= f = Parser $ \s ->
                case parse mp s of
                     Nothing -> Nothing
                     Just (v,r) -> parse (f v) r
    return x = Parser $ \s -> Just (x,s)

instance Applicative Parser where
    af <*> mp = 
        do 
            f <- af
            v <- mp
            return $ f v
    pure = return

instance Functor Parser where 
    fmap  f mp = 
        do 
            x <- mp
            return $ f x

instance Alternative Parser where
    empty = failParser
    p1 <|> p2 = Parser $ \s ->
                        case parse p1 s of
                            Nothing -> parse p2 s
                            pair  -> pair

failParser :: Parser a 
failParser = Parser $ \s -> Nothing

charParser :: Char -> Parser Char
charParser c = Parser $ \s ->
                case s of
                    (x:xs) -> if (x == c) then Just (x, xs) else Nothing
                    _ -> Nothing

plusParser :: Parser a -> Parser [a]
plusParser p =
    do 
        x <- p
        xs <- starParser p
        return (x:xs)

starParser :: Parser a -> Parser [a]
starParser p = (plusParser p) <|> (return [])

whitespaceParser :: Parser String
whitespaceParser = starParser (charParser ' ')

predicateParser :: (Char -> Bool) -> Parser Char
predicateParser p = Parser $ \s ->
                case s of
                    (x:xs) -> if p x then Just (x, xs) else Nothing
                    _ -> Nothing

whichExpr :: Parser Lambda
whichExpr =
    do
        expr <- varParser <|> aplicationParser <|> absParser
        return expr

varParser :: Parser Lambda
varParser =
    do
        x <- plusParser (predicateParser isLetter)
        return (Var x)

absParser :: Parser Lambda
absParser =
    do
        charParser '\\'
        x <- plusParser (predicateParser isLetter)
        charParser '.'
        e <- whichExpr
        return (Abs x e)

aplicationParser :: Parser Lambda
aplicationParser =
    do
        charParser '('
        e1 <- whichExpr
        whitespaceParser
        e2 <- whichExpr
        charParser ')'
        return (App e1 e2)

-- 2.1. / 3.2.
parseLambda :: String -> Lambda
parseLambda s = case parse whichExpr s of
                    Just (expr, "") -> expr
                    _ -> error "pica"

-- 3.3.
parseLine :: String -> Either String Line
parseLine = undefined
