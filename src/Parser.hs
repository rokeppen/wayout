module Parser (parse, parseLevels) where

import           Control.Applicative
import           Control.Monad
import           Data.Char
import           Def

-- Based on:
-- http://www.cs.nott.ac.uk/~pszgmh/pearl.pdf

-- The type of parsers
newtype Parser a = Parser (String -> [(a, String)])

-- Apply a parser
apply :: Parser a -> String -> [(a, String)]
apply (Parser f) = f 

-- Return parsed value, assuming at least one successful parse
parse :: Parser a -> String -> a
parse m s  =  one [ x | (x, t) <- apply m s, t == "" ]
  where one []                 = error "no parse"
        one [x]                = x
        one xs | length xs > 1 = error "ambiguous parse"

-- Parsers form a monad

--   class Monad m where
--     return :: a -> m a
--     (>>=) :: m a -> (a -> m b) -> m b

instance Functor Parser where
  fmap = liftM

instance Applicative Parser where
  pure  = return
  (<*>) = ap

instance Alternative Parser where
  (<|>) = mplus
  empty = mzero

instance Monad Parser where
  return x = Parser $ \s -> [ (x, s) ]
  m >>= k  = Parser $ \s -> [ (y, u) | (x, t) <- apply m s
                                     , (y, u) <- apply (k x) t ]

-- Parsers form a monad with sums

-- class MonadPlus m where
--     mzero :: m a
--     mplus :: m a -> m a -> m a

instance MonadPlus Parser where
  mzero     = Parser $ const []
  mplus m n = Parser $ \s -> apply m s ++ apply n s

-- Parse one character
char :: Parser Char
char = Parser f
  where f []    = []
        f (c:s) = [(c,s)]

-- Parse a character satisfying a predicate (e.g., isDigit)
spot :: (Char -> Bool) -> Parser Char
spot p = do c <- char
            guard (p c)
            return c

-- Match a given character
token :: Char -> Parser Char
token c = spot (== c)

-- match a given string
match :: String -> Parser String
match = mapM token

-- match zero or more occurrences
star :: Parser a -> Parser [a]
star p = plus p `mplus` return []

-- match one or more occurrences
plus :: Parser a -> Parser [a]
plus p = do x <- p
            xs <- star p
            return (x:xs)

-- match a natural number
parseNat :: Parser Int
parseNat = do s <- plus (spot isDigit)
              return (read s)

-- match a negative number
parseNeg :: Parser Int
parseNeg = do token '-'
              n <- parseNat
              return (-n)

-- match an integer
parseInt :: Parser Int
parseInt = parseNat `mplus` parseNeg

-- match an occurence of a string from a list
parseListElem :: [String] -> Parser String
parseListElem [x]    = match x
parseListElem (x:xs) = match x `mplus` parseListElem xs

-- match whitespace
parseWhitespace :: Parser [String]
parseWhitespace = star $ parseListElem [" ","\t"]

--match the type of a grid
parseType :: Parser String
parseType = parseListElem ["HEX","SQUARE"]

-- match an end-of-line-character
parseEnd :: Parser String
parseEnd = parseListElem ["\r","\n"]

-- match everything until a percent sign is met
parseAll :: Parser String
parseAll = plus $ spot (/='%')

-- match comments between percent signs
parseComment :: Parser String
parseComment = do token '%'
                  x <- parseAll
                  token '%'
                  return x

-- match a color
parseColor :: Parser Color
parseColor = do c <- parseListElem["White","Red"]
                if c == "White"
                   then return White
                   else return Red

-- match a tile
parseTile :: Parser (Int, Int, Color)
parseTile = do parseWhitespace
               token '('
               parseWhitespace
               x <- parseInt
               parseWhitespace
               token ','
               parseWhitespace
               y <- parseInt
               parseWhitespace
               token ','
               parseWhitespace
               c <- parseColor
               parseWhitespace
               token ')'
               return (x,y,c)

-- match a Game
parseGame :: Parser (Game Wgt)
parseGame = do star $ parseComment `mplus` parseEnd
               t <- parseType
               tilesRaw <- plus parseTile
               parseWhitespace
               parseEnd
               if t == "HEX"
                  then do let tiles = map (\(x,y,c) -> HTile (x,y) c) tilesRaw
                          return $ Game (HGrid tiles) 0 (HCursor (0,0))
                  else do let tiles = map (\(x,y,c) -> STile (x,y) c) tilesRaw
                          return $ Game (SGrid tiles) 0 (SCursor (0,0))

-- match a levelfile
parseLevels :: Parser (Levels Wgt)
parseLevels = do levellist <- plus parseGame
                 star $ parseComment `mplus` parseEnd
                 return $ Levels levellist

