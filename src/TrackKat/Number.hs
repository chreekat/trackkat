-- | Decimal numbers as trackkat's text files write them.
module TrackKat.Number
    ( parseNumber
    , renderNumber
    , parseExact
    , renderExact
    , parseNatural
    , parseCount
    , renderNatural
    )
where

import Control.Monad (guard)
import Data.Bits (bit, shiftL, shiftR)
import Data.Char (digitToInt, intToDigit, isDigit)
import Data.List (dropWhileEnd, unsnoc)
import Data.Ratio ((%))
import Numeric (floatToDigits, showFFloat)

-- | A decimal number such as @-12@, @0.5@ or @.25@.
parseNumber :: String -> Maybe Double
parseNumber ('-' : rest) = negate <$> parseNumber rest
parseNumber str = case break (== '.') str of
    (whole, frac)
        | all isDigit whole
        , fracDigits <- drop 1 frac
        , all isDigit fracDigits
        , not (null whole && null fracDigits)
        , frac == "" || not (null fracDigits) ->
            Just (digits whole + digits fracDigits / 10 ^^ length fracDigits)
    _ -> Nothing
    where
        digits = foldl (\acc d -> acc * 10 + fromIntegral (digitToInt d)) 0

-- | The number nearest a decimal such as @660.2235@ or @-0.5@, with digits
-- either side of its point, or, as small and large ones were once written,
-- @5.0e-2@.
parseExact :: String -> Maybe Double
parseExact ('-' : rest) = do
    guard (take 1 rest /= "-")
    negate <$> parseExact rest
parseExact str = do
    let (mantissa, power) = break (== 'e') str
        (whole, point) = break (== '.') mantissa
        decimals = drop 1 point
    guard (not (null whole) && (null point || not (null decimals)))
    digits <- parseNatural (whole ++ decimals)
    tens <- case power of
        "" -> Just 0
        'e' : '-' : by -> negate <$> upTo3 by
        'e' : by -> upTo3 by
        _ -> Nothing
    pure (fromRational (digits % 10 ^ length decimals * 10 ^^ tens))
    where
        -- Numbers have exponents of up to three digits.
        upTo3 by = guard (length by <= 3) *> parseNatural by

-- | A number, not infinite or not a number, in the fewest digits that
-- 'parseExact' reads back as the very same number, with at least one either
-- side of its point: @660.2235@, @320.0@.
renderExact :: Double -> String
renderExact x
    | x < 0 || isNegativeZero x = '-' : renderExact (negate x)
    | places <= 0 = "0." ++ replicate (negate places) '0' ++ digits
    | otherwise = case splitAt places (digits ++ replicate (places - length digits) '0') of
        (whole, "") -> whole ++ ".0"
        (whole, decimals) -> whole ++ "." ++ decimals
    where
        (ds, places) = floatToDigits 10 x
        digits = map intToDigit ds

-- | The whole number, zero or more, that one or more decimal digits spell.
parseNatural :: String -> Maybe Integer
parseNatural str = do
    guard (not (null str) && all isDigit str)
    pure (foldl (\acc d -> acc * 10 + toInteger (digitToInt d)) 0 str)

-- | The whole number, zero or more and no more than an 'Int' holds, that
-- one or more decimal digits spell.
parseCount :: String -> Maybe Int
parseCount str = case parseNatural str of
    Just n | n <= toInteger (maxBound :: Int) -> Just (fromInteger n)
    _ -> Nothing

-- | A whole number, zero or more, in decimal digits.
renderNatural :: Integer -> String
renderNatural n
    | n < 10 = [intToDigit (fromInteger n)]
    | otherwise = renderNatural (n `div` 10) ++ [intToDigit (fromInteger (n `mod` 10))]

-- | A number with no more decimals than it needs, up to four: its
-- shortest decimal (as 'floatToDigits' gives it) rounded to four, halves to
-- even.
renderNumber :: Double -> String
renderNumber x
    | x < 0 || isNegativeZero x = '-' : renderNumber (negate x)
    | Just n <- clearTenThousandths x = case n `quotRem` 10000 of
        (whole, 0) -> renderNatural whole
        (whole, decimals) ->
            let digits = renderNatural decimals
             in renderNatural whole ++ "." ++ dropWhileEnd (== '0') (replicate (4 - length digits) '0' ++ digits)
    | otherwise =
        let fixed = showFFloat (Just 4) x ""
            trimmed = dropWhileEnd (== '0') fixed
         in case unsnoc trimmed of
                Just (whole, '.') -> whole
                _ -> trimmed

-- | How many ten-thousandths a number of at least nothing is nearest, where
-- its shortest decimal is sure to be nearest as many. That decimal is within
-- half a step of the doubles of the number, which is 5000 / 2 ^ places
-- ten-thousandths; so it is when the number is further than that from
-- halfway between two ten-thousandths, as only one whose steps are under
-- a ten-thousandth can be.
clearTenThousandths :: Double -> Maybe Integer
clearTenThousandths x
    | isNaN x || isInfinite x || power >= 0 = Nothing
    | abs (2 * past - bit places) > 10000 = Just (if 2 * past < bit places then whole else whole + 1)
    | otherwise = Nothing
    where
        (mantissa, power) = decodeFloat x
        places = negate power
        -- x * 10000 is whole + past / 2 ^ places, past under 2 ^ places.
        scaled = mantissa * 10000
        whole = scaled `shiftR` places
        past = scaled - whole `shiftL` places
