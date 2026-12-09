-- | Decimal numbers as trackkat's text files write them.
module Test.Number (tests) where

import Data.Char (isDigit)
import Data.List (dropWhileEnd, unsnoc)
import Numeric (showFFloat)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

import Test.Gen (close, genWritten, shrinkWithin, shrinkWritten)
import TrackKat.Number

tests :: TestTree
tests =
    testGroup
        "Number"
        [ testProperty "a number read from up to four decimals is read back the same once written" $
            \(Written x) ->
                parseNumber (renderNumber x) === Just x
        , testProperty "a number is written to the nearest ten-thousandth, with no more decimals than it needs" $
            \(UpToAMillion x) ->
                let text = renderNumber x
                    decimals = drop 1 (dropWhile (/= '.') text)
                 in counterexample text $
                        conjoin
                            [ maybe (property False) (close 5.0001e-5 x) (parseNumber text)
                            , property (length decimals <= 4)
                            , property (null decimals || last decimals /= '0')
                            , property (last text /= '.')
                            ]
        , testProperty "a number is written as its shortest decimal is, rounded to four decimals, halves to even" $
            \(AnyNumber x) -> renderNumber x === shortestToFour x
        , testProperty "a number written exactly is read back as the very same number" $ \x ->
            parseExact (renderExact x) === Just x
          -- Earlier recordings' cameras were written so.
        , testProperty "a number written as show writes one is read as that number" $ \x ->
            parseExact (show (x :: Double)) === Just x
        , testProperty "a number of an everyday size is written exactly as show writes it" $
            \(Everyday x) ->
                renderExact x === show x .&&. renderExact (negate x) === show (negate x)
        , testProperty "a whole number is read back as written, in digits alone" $ \(NonNegative n) ->
            parseNatural (renderNatural n) === Just n .&&. property (all isDigit (renderNatural n))
        , testProperty "a number written, read and written again is written the same" $
            \(UpToAMillion x) ->
                fmap renderNumber (parseNumber (renderNumber x)) === Just (renderNumber x)
        , testProperty "digits, with a point before some of them or none, are a number, negative after a minus, and nothing else is" $
            \(Scrawl text) ->
                let (whole, rest) = span isDigit text
                    decimal = case rest of
                        "" -> not (null whole)
                        '.' : more -> not (null more) && all isDigit more
                        _ -> False
                 in (parseNumber text /= Nothing) === decimal .&&. parseNumber ('-' : text) === fmap negate (parseNumber text)
        ]

-- | A number's shortest decimal, as 'showFFloat' rounds it to four
-- decimals, with no more of them than it needs.
shortestToFour :: Double -> String
shortestToFour x =
    let trimmed = dropWhileEnd (== '0') (showFFloat (Just 4) x "")
     in case unsnoc trimmed of
            Just (whole, '.') -> whole
            _ -> trimmed

-- | Any number, of either sign and any size, and not a number; mostly a
-- few steps of the doubles from halfway between two ten-thousandths, of
-- any number of digits; simplest nothing.
newtype AnyNumber = AnyNumber Double
    deriving (Show)

instance Arbitrary AnyNumber where
    arbitrary =
        AnyNumber
            <$> frequency
                [ (1, arbitrary)
                , (1, elements [0, -0, 1 / 0, -1 / 0, 0 / 0, 5.0e-324, 2 ^ (39 :: Int), 2 ^ (53 :: Int)])
                , (1, (\sign tens -> sign * 10 ** tens) <$> elements [1, -1] <*> choose (-20, 20))
                , (5, nearHalfway)
                ]
        where
            nearHalfway = do
                sign <- elements [1, -1]
                digits <- chooseInt (0, 20)
                halfway <- (+ 0.5) . fromInteger <$> chooseInteger (0, 10 ^ digits)
                steps <- chooseInteger (-3, 3)
                let (m, e) = decodeFloat (halfway / 10000 :: Double)
                pure (sign * encodeFloat (m + steps) e)
    shrink (AnyNumber x) = [AnyNumber 0 | not (x == 0 && not (isNegativeZero x))]

-- | A number as trackkat's text files give one, of up to four decimals and
-- up to ten thousand either way (see 'genWritten').
newtype Written = Written Double
    deriving (Show)

instance Arbitrary Written where
    arbitrary = Written <$> genWritten (-100000000, 100000000)
    shrink (Written x) = Written <$> shrinkWritten x

-- | Any number up to a million either way.
newtype UpToAMillion = UpToAMillion Double
    deriving (Show)

instance Arbitrary UpToAMillion where
    arbitrary = UpToAMillion <$> choose (-1e6, 1e6)
    shrink (UpToAMillion x) = UpToAMillion <$> shrinkWithin (-1e6, 1e6) 0 x

-- | A number of an everyday size: from a tenth to short of ten million,
-- between which show writes a number without an exponent.
newtype Everyday = Everyday Double
    deriving (Show)

instance Arbitrary Everyday where
    arbitrary = Everyday <$> choose (0.1, 9999999)
    shrink (Everyday x) = Everyday <$> shrinkWithin (0.1, 9999999) 1 x

-- | Text of what numbers are written with, and a little else; simpler
-- shorter.
newtype Scrawl = Scrawl String
    deriving (Show)

instance Arbitrary Scrawl where
    arbitrary = Scrawl <$> listOf (elements "0123456789.e ")
    shrink (Scrawl text) = Scrawl <$> shrinkList (const []) text
