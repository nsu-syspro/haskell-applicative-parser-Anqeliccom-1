{-# OPTIONS_GHC -Wall #-}
-- The above pragma enables all warnings

module Task3 where

import Parser
import Data.Char (toLower, isDigit)
import Data.List (intercalate)
import ParserCombinators
import Control.Applicative
import Task2
import Control.Monad (replicateM)

-- | JSON representation
--
-- See <https://www.json.org>
--
data JValue =
    JObject [(String, JValue)]
  | JArray [JValue]
  | JString String
  | JNumber Double
  | JBool Bool
  | JNull
 deriving (Show, Eq)

-- | Parses JSON value
--
-- See full grammar at <https://www.json.org>
--
-- Usage example:
--
-- >>> parse json "{}"
-- Parsed (JObject []) (Input 2 "")
-- >>> parse json "null"
-- Parsed JNull (Input 4 "")
-- >>> parse json "true"
-- Parsed (JBool True) (Input 4 "")
-- >>> parse json "3.14"
-- Parsed (JNumber 3.14) (Input 4 "")
-- >>> parse json "{{}}"
-- Failed [PosError 0 (Unexpected '{'),PosError 1 (Unexpected '{')]
--

skipSpaces :: Parser a -> Parser a
skipSpaces p = spaces *> p <* spaces

symbol :: String -> Parser String
symbol s = skipSpaces (string s)

sepByComma :: Parser a -> Parser [a]
sepByComma p = (:) <$> p <*> many (symbol "," *> p)

jNull :: Parser JValue
jNull = JNull <$ string "null"

jBool :: Parser JValue
jBool = (JBool True <$ string "true") <|> (JBool False <$ string "false")

jNumber :: Parser JValue
jNumber = JNumber . read <$> numberStr
  where
    sign = string "-" <|> pure ""
    integer = string "0" <|> ((:) <$> nonZeroDigit <*> many digit)
    fraction = ((:) <$> char '.' <*> some digit) <|> pure ""

    exponent' = ((\e s ds -> e : s ++ ds)
      <$> satisfy (\ch -> ch == 'e' || ch == 'E')
      <*> (string "+" <|> string "-" <|> pure "")
      <*> some digit) <|> pure ""

    numberStr = (\s i f e -> s ++ i ++ f ++ e) <$> sign <*> integer <*> fraction <*> exponent'

pString :: Parser String
pString = char '"' *> (concat <$> many jChar) <* char '"'
  where
    jChar = ((:[]) <$> satisfy (\ch -> ch /= '"' && ch /= '\\')) <|> (char '\\' *> escape)

    escape = ("\\" ++) <$> choice
      [ "\"" <$ char '"', "\\" <$ char '\\', "/" <$ char '/',
        "n" <$ char 'n', "r" <$ char 'r', "t" <$ char 't',
        "b" <$ char 'b', "f" <$ char 'f',
        ('u' :) <$ char 'u' <*> replicateM 4 hexDigit
      ]

    hexDigit = satisfy (\ch -> isDigit ch || ch `elem` "abcdefABCDEF")

jString :: Parser JValue
jString = JString <$> pString

jArray :: Parser JValue
jArray = JArray <$> (char '[' *> (sepByComma json <|> (spaces *> pure [])) <* char ']')

jObject :: Parser JValue
jObject = JObject <$> (char '{' *> (sepByComma pair <|> (spaces *> pure [])) <* char '}')
  where
    pair = (\k _ v -> (k, v)) <$> skipSpaces pString <*> string ":" <*> json

json :: Parser JValue
json = skipSpaces (choice [jNull, jBool, jNumber, jString, jArray, jObject])

-- * Rendering helpers

-- | Renders given JSON value as oneline string
render :: JValue -> String
render = concatMap readable . renderTokens
  where
    -- Adds some nice spacing for readability
    readable ":" = ": "
    readable "," = ", "
    readable s   = s

-- | Renders given JSON value as list of separate tokens ready for pretty printing
renderTokens :: JValue -> [String]
renderTokens JNull        = ["null"]
renderTokens (JBool b)    = [map toLower $ show b]
renderTokens (JNumber d)  = [show d]
renderTokens (JString s)  = ["\"" ++ s ++ "\""]
renderTokens (JArray xs)  = ["["] ++ intercalate [","] (map renderTokens xs) ++ ["]"]
renderTokens (JObject xs) = ["{"] ++ intercalate [","] (map renderPair xs) ++ ["}"]
 where
  renderPair :: (String, JValue) -> [String]
  renderPair (k, v) = ["\"" ++ k ++ "\""] ++ [":"] ++ renderTokens v

-- | Renders 'Parsed' or 'Failed' value as string
renderParsed :: Parsed JValue -> String
renderParsed (Parsed v _) = render v
renderParsed (Failed err) = show err

-- | Parses given file as JSON and renders result
renderJSONFile :: String -> IO String
renderJSONFile file = renderParsed <$> parseJSONFile file

-- | Parses given file as JSON
parseJSONFile :: String -> IO (Parsed JValue)
parseJSONFile file = parse json <$> readFile file
