{-# OPTIONS_GHC -Wall #-}
-- The above pragma enables all warnings

module Task2 where

import Parser
import Data.Char (isDigit)
import ParserCombinators
import Control.Applicative

-- | Date representation
--
-- Date parts are expected to be in following ranges
--
-- 'Day' in @[1..31]@
-- 'Month' in @[1..12]@
-- 'Year' is any non-negative integer
--
data Date = Date Day Month Year
  deriving (Show, Eq)

newtype Day   = Day   Int deriving (Show, Eq)
newtype Month = Month Int deriving (Show, Eq)
newtype Year  = Year  Int deriving (Show, Eq)

-- | Parses date in one of three formats given as BNF
--
-- @
-- date ::= dotFormat | hyphenFormat | usFormat
--
-- dotFormat ::= day "." month "." year
-- hyphenFormat ::= day "-" month "-" year
-- usFormat ::= monthName " " usDay " " year
--
-- usDay ::= nonZeroDigit | "1" digit | "2" digit | "30" | "31"
-- day ::= "0" nonZeroDigit | "1" digit | "2" digit | "30" | "31"
-- month ::= "0" nonZeroDigit | "10" | "11" | "12"
-- year ::= number
--
-- number ::= digit | number digit
-- digit ::= "0" | nonZeroDigit
-- nonZeroDigit ::= "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9"
--
-- monthName ::= "Jan" | "Feb" | "Mar" | "Apr" | "May" | "Jun" | "Jul" | "Aug" | "Sep" | "Oct" | "Nov" | "Dec"
-- @
--
-- Usage example:
--
-- >>> parse date "01.01.2012"
-- Parsed (Date (Day 1) (Month 1) (Year 2012)) (Input 10 "")
-- >>> parse date "12.12.2012"
-- Parsed (Date (Day 12) (Month 12) (Year 2012)) (Input 10 "")
-- >>> parse date "12-12-2012"
-- Parsed (Date (Day 12) (Month 12) (Year 2012)) (Input 10 "")
-- >>> parse date "Dec 12 2012"
-- Parsed (Date (Day 12) (Month 12) (Year 2012)) (Input 11 "")
-- >>> parse date "Jan 1 2012"
-- Parsed (Date (Day 1) (Month 1) (Year 2012)) (Input 10 "")
-- >>> parse date "Feb 31 2012"
-- Parsed (Date (Day 31) (Month 2) (Year 2012)) (Input 11 "")
-- >>> parse date "12/12/2012"
-- Failed [PosError 2 (Unexpected '/'),PosError 0 (Unexpected '1')]
--
date :: Parser Date
date = dotFormat <|> hyphenFormat <|> usFormat

digit :: Parser Char
digit = satisfy isDigit

nonZeroDigit :: Parser Char
nonZeroDigit = satisfy (\ch -> isDigit ch && ch /= '0')

number :: Parser Int
number = read <$> some digit

combine :: Char -> Parser Char -> Parser String
combine d p = (:) <$> char d <*> ((:[]) <$> p)

pUsDay :: Parser Day
pUsDay = Day . read <$> choice [string "30", string "31", combine '1' digit, combine '2' digit, (:[]) <$> nonZeroDigit]

pDay :: Parser Day
pDay = Day . read <$> choice [string "30", string "31", combine '1' digit, combine '2' digit, combine '0' nonZeroDigit]

pMonth :: Parser Month
pMonth = Month . read <$> choice [string "10", string "11", string "12", combine '0' nonZeroDigit]

pYear :: Parser Year
pYear = Year <$> number

pMonthName :: Parser Month
pMonthName = choice [Month i <$ string name | (i, name) <- zip [1..] months]
  where 
    months = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

dotFormat :: Parser Date
dotFormat = Date <$> pDay <* char '.' <*> pMonth <* char '.' <*> pYear

hyphenFormat :: Parser Date
hyphenFormat = Date <$> pDay <* char '-' <*> pMonth <* char '-' <*> pYear

usFormat :: Parser Date
usFormat = flip Date <$> pMonthName <* char ' ' <*> pUsDay <* char ' ' <*> pYear
