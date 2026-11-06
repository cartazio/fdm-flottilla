-- Numeric spelling at the configuration boundary; no physical-unit policy.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Number (decimal, rational, integer) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import Text.Read (readMaybe)

digit :: Char -> Bool
digit c = c >= '0' && c <= '9'
digits :: String -> Bool
digits xs = not (null xs) && all digit xs
sign :: String -> (String,String)
sign ('+':xs) = ("",xs)
sign ('-':xs) = ("-",xs)
sign xs = ("",xs)

clean :: Text -> Maybe String
clean input =
    let original = T.unpack input
    in if all (\(before,c,after) -> c /= '_' || digit before && digit after)
        (zip3 (' ':original) original (drop 1 original ++ " "))
        then Just (filter (/= '_') original) else Nothing

normalized :: Text -> Maybe String
normalized input = do
    spelling <- clean input
    let (prefix,unsigned) = sign spelling
        (mantissa,exponentPart) = break (\c -> c == 'e' || c == 'E') unsigned
    suffix <- case exponentPart of
        [] -> Just ""
        _:rest -> let (s,ds) = sign rest in if digits ds then Just ("e" ++ s ++ ds) else Nothing
    value <- case break (== '.') mantissa of
        (whole,[]) | digits whole -> Just whole
        (whole,'.':fraction) | all digit whole && all digit fraction && not (null (whole ++ fraction)) ->
            Just ((if null whole then "0" else whole) ++ "." ++ (if null fraction then "0" else fraction))
        _ -> Nothing
    pure (prefix ++ value ++ suffix)

decimal :: Text -> Maybe Double
decimal input = normalized input >>= readMaybe

-- Exact nominal decimal, not a statement about calibration uncertainty.
rational :: Text -> Maybe Rational
rational input = do
    spelling <- normalized input
    case TR.rational (T.pack spelling) of
        Right (value,rest) | T.null rest -> Just value
        _ -> Nothing

integer :: Text -> Maybe Integer
integer input = do
    spelling <- clean input
    let (prefix,value) = sign spelling
    if digits value then readMaybe (prefix ++ value) else Nothing
