-- Numeric parameter syntax shared by Klipper command elaborators.
-- Author: Carter Schonwald
module Fleetholm.GCode.Number (decimal, integer) where

import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

-- Consume an already-tokenized value. Traditional G-code tokenization splits
-- at letters (including E); extended parameters may retain an exponent.
-- Range and finite-value checks belong to the consuming command.
decimal :: Text -> Maybe Double
decimal raw =
    let text = T.unpack (T.strip raw)
        (sign, body) = case text of
            '+' : rest -> ("", rest)
            '-' : rest -> ("-", rest)
            _ -> ("", text)
        (mantissa, suffix) = break (\c -> c == 'e' || c == 'E') body
        digits c = c >= '0' && c <= '9'
        valid = not (null mantissa) && any digits mantissa && all (\c -> digits c || c == '.') mantissa
            && length (filter (== '.') mantissa) <= 1
            && case suffix of
                [] -> True
                _ : expDigits -> case expDigits of
                    '+' : rest -> not (null rest) && all digits rest
                    '-' : rest -> not (null rest) && all digits rest
                    _ -> not (null expDigits) && all digits expDigits
        leading = case mantissa of '.' : _ -> '0' : mantissa; _ -> mantissa
        trailing = case reverse leading of '.' : _ -> leading ++ "0"; _ -> leading
    in if valid then readMaybe (sign ++ trailing ++ suffix) else Nothing

integer :: Text -> Maybe Integer
integer raw =
    let stripped = T.unpack (T.strip raw)
        value = case stripped of '+' : rest -> rest; _ -> stripped
        digits = case value of '-' : rest -> rest; _ -> value
    in if not (null digits) && all (\c -> c >= '0' && c <= '9') digits
        then readMaybe value else Nothing
