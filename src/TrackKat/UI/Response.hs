-- | What the response's controls show of each axis's curve, whose text, as
-- the settings file has it, is what the user changes. Its controls are made
-- by "TrackKat.Gui.Response".
module TrackKat.UI.Response
    ( CurveAxis (..)
    , axisSetting
    , axisName
    , axisRange
    , CurveShown (..)
    , curveShown
    , multiplierText
    , typedMultiplier
    , Step (..)
    , stepMultiplier
    , multiplierToChange
    )
where

import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, unsnoc)
import Text.Printf (printf)

import TrackKat.Config (parseCurve)
import TrackKat.Number (parseNumber)
import TrackKat.Response (Curve (..), Multiplier (..), leanRange, pitchRange, rollRange, yawRange)

-- | An axis with a curve, in the order the window shows them.
data CurveAxis = Yaw | Pitch | Roll | X | Y | Z
    deriving (Eq, Show, Enum, Bounded)

-- | Its curve's name in the settings file.
axisSetting :: CurveAxis -> String
axisSetting = map toLower . show

axisName :: CurveAxis -> String
axisName = show

-- | The end of its view's range.
axisRange :: CurveAxis -> Double
axisRange Yaw = yawRange
axisRange Pitch = pitchRange
axisRange Roll = rollRange
axisRange _ = leanRange

-- | What a curve's controls show of it.
data CurveShown = CurveShown
    { multiplierShown :: Maybe String
      -- ^ the multiplier, or Nothing to leave it as it is
    , precisionShown :: Int
    , noteShown :: String
    }
    deriving (Eq, Show)

-- | What a curve's text shows in its controls. A curve that isn't a
-- multiplier shows at its overall slope and no curve, ready to replace it.
curveShown :: CurveAxis -> String -> CurveShown
curveShown axis text = case reading axis text of
    Nothing -> CurveShown Nothing 0 "Can't read this text"
    Just (Multiplied f p) -> CurveShown (Just (number f)) (roundHalfUp p) (reachNote axis f)
    Just (ByPoints f) -> CurveShown (Just (number f)) 0 "Custom, by points"

-- | A curve as its controls see it.
data Reading
    = -- | a multiplier, with its curve
      Multiplied Double Double
    | -- | points, at their overall slope
      ByPoints Double

reading :: CurveAxis -> String -> Maybe Reading
reading axis text = case parseCurve (axisRange axis) text of
    Left _ -> Nothing
    Right (Expo m) -> Just (Multiplied (factor m) (precision m))
    Right (Points [(i, o)]) | o > 0 -> Just (Multiplied (o / i) 0)
    Right (Points ps) -> Just (ByPoints (case reverse ps of (i, o) : _ -> o / i; [] -> 1))

-- | What a multiplier means: the head movement that reaches the end of the
-- view's range.
reachNote :: CurveAxis -> Double -> String
reachNote axis f = case axis of
    Yaw -> degrees "turn looks behind"
    Pitch -> degrees "nod looks straight up"
    Roll -> degrees "tilt rolls 90°"
    Y -> mm "rise moves 300 mm"
    _ -> mm "lean moves 300 mm"
    where
        reach = axisRange axis / f
        shown =
            number
                ( if reach < 10
                    then fromIntegral (roundHalfUp (reach * 10) :: Int) / 10
                    else fromIntegral (roundHalfUp reach :: Int)
                )
        degrees what = shown ++ "° " ++ what
        mm what = shown ++ " mm " ++ what

-- | The text of a curve that is a multiplier, with a curve of 0 to 100.
multiplierText :: Double -> Int -> String
multiplierText f 0 = "1:" ++ number f
multiplierText f p = "1:" ++ number f ++ ", curve " ++ show p

-- | A multiplier as typed, if it is a number above 0 and up to 1000.
typedMultiplier :: String -> Maybe Double
typedMultiplier typed = case parseNumber (trim typed) of
    Just f | f > 0, f <= 1000 -> Just f
    _ -> Nothing
    where
        trim = dropWhileEnd isSpace . dropWhile isSpace

-- | Which way an arrow steps a multiplier.
data Step = StepUp | StepDown
    deriving (Eq, Show)

-- | A multiplier stepped to the next half, no lower than a half.
stepMultiplier :: Step -> Double -> Double
stepMultiplier step f = max 1 halves / 2
    where
        halves = case step of
            StepUp -> fromIntegral (floor (f * 2 + 1e-6) :: Int) + 1
            StepDown -> fromIntegral (ceiling (f * 2 - 1e-6) :: Int) - 1

-- | The multiplier the arrows or the curve slider change, given the one
-- typed and the curve's text: the one typed, if it can be, else the curve's,
-- else 1.
multiplierToChange :: CurveAxis -> String -> String -> Double
multiplierToChange axis typed text = case (typedMultiplier typed, reading axis text) of
    (Just f, _) -> f
    (_, Just (Multiplied f _)) -> f
    (_, Just (ByPoints f)) -> f
    (_, Nothing) -> 1

-- | A number with no more decimals than it needs, up to two.
number :: Double -> String
number x = case unsnoc (dropWhileEnd (== '0') (printf "%.2f" x)) of
    Just (whole, '.') -> whole
    Just (whole, d) -> whole ++ [d]
    Nothing -> "0"

roundHalfUp :: Double -> Int
roundHalfUp x = floor (x + 0.5)
