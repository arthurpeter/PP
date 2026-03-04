{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use lambda-case" #-}
{-# HLINT ignore "Use <$>" #-}
module Parser (parseLambda, parseLine) where
import Control.Monad
import Control.Applicative
import Data.Char

import Lambda
import Binding

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Functor Parser where
    fmap f (Parser p) = Parser $ \input -> case p input of
        Nothing -> Nothing
        Just (x, rest) -> Just (f x, rest)

instance Applicative Parser where
    pure x = Parser $ \input -> Just (x, input)
    (Parser pf) <*> (Parser pa) = Parser $ \input -> case pf input of
        Nothing -> Nothing
        Just (f, rest) -> case pa rest of
            Nothing -> Nothing
            Just (x, rest') -> Just (f x, rest')

instance Monad Parser where
    (Parser p) >>= f = Parser $ \input -> case p input of
        Nothing -> Nothing
        Just (x, rest) -> parse (f x) rest

instance Alternative Parser where
    empty = Parser $ const Nothing
    (Parser p1) <|> (Parser p2) = Parser $ \input -> case p1 input of
        Nothing -> p2 input
        result -> result

-- Basic parsers
char :: Char -> Parser Char
char c = Parser $ \input -> case input of
    (x:xs) | x == c -> Just (x, xs)
    _ -> Nothing 

variable :: Parser String
variable = some $ Parser $ \input -> case input of
    (x:xs) | isLower x -> Just(x, xs)
    _ -> Nothing

macro :: Parser String
macro = some $ Parser $ \input -> case input of
    (x:xs) | isUpper x || isNumber x -> Just (x, xs)
    _ -> Nothing

-- Function to skip spaces
spaces :: Parser String
spaces = many (char ' ')

-- Main parser
parseLambdaParser :: Parser Lambda
parseLambdaParser = parseAbs <|> parseApp <|> parseVar <|> parseMacro

-- Lambda expression parsers
parseVar :: Parser Lambda
parseVar = Var <$> variable

parseAbs :: Parser Lambda
parseAbs = do
    char '\\'
    x <- variable
    char '.'
    e <- parseLambdaParser
    return $ Abs x e

parseApp :: Parser Lambda
parseApp = do
    char '('
    e1 <- parseLambdaParser
    spaces
    e2 <- parseLambdaParser
    char ')'
    return $ App e1 e2


-- Parser for macros
parseMacro :: Parser Lambda
parseMacro = do
    name <- macro
    return $ Macro name

-- Function to run the parser
runParser :: Parser a -> String -> Maybe a
runParser p input = case parse p input of
    Just (result, "") -> Just result
    _ -> Nothing

-- 2.1. / 3.2.
parseLambda :: String -> Lambda
parseLambda input = case runParser parseLambdaParser input of
    Just result -> result
    Nothing -> error "Failed to parse lambda expression"

-- 3.3.
parseLine :: String -> Either String Line
parseLine input =
    case runParser parseEvalLine input of
        Just evalLine -> Right evalLine
        Nothing -> case runParser parseBindingLine input of
            Just bindingLine -> Right bindingLine
            Nothing -> Left "Failed to parse line"
  where
    -- Parser for evaluation lines
    parseEvalLine :: Parser Line
    parseEvalLine = do
        expr <- parseLambdaParser
        return $ Eval expr

    -- Parser for binding lines
    parseBindingLine :: Parser Line
    parseBindingLine = do
        name <- macro
        spaces
        char '='
        spaces
        expr <- parseLambdaParser
        return $ Binding name expr

