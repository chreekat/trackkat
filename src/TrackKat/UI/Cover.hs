-- | The cover over the calibration's buttons, Calibrate now and Clear
-- calibration, against pressing them by mistake: lifted to reach them, and
-- closing again by itself. It is drawn by "TrackKat.Gui.Calibration".
module TrackKat.UI.Cover
    ( Cover
    , closedCover
    , LiftedBy (..)
    , Nearness (..)
    , Keyboard (..)
    , isLifted
    , pressCover
    , watchCover
    )
where

import Data.Word (Word64)

-- | The cover, closed or lifted.
data Cover
    = CoverClosed
    | -- | how, and when, in milliseconds, it was last kept up
      CoverLifted LiftedBy Word64
    deriving (Eq, Show)

closedCover :: Cover
closedCover = CoverClosed

-- | What lifted the cover.
data LiftedBy = ByMouse | ByKeyboard
    deriving (Eq, Show)

-- | Whether the mouse is near the cover.
data Nearness = Near | Away
    deriving (Eq, Show)

-- | Whether the keyboard is on the cover or a button under it.
data Keyboard = KeyboardOnIt | KeyboardElsewhere
    deriving (Eq, Show)

isLifted :: Cover -> Bool
isLifted CoverClosed = False
isLifted CoverLifted{} = True

-- | Press the cover at a time, in milliseconds: lift it, or close it again.
pressCover :: LiftedBy -> Word64 -> Cover -> Cover
pressCover by now CoverClosed = CoverLifted by now
pressCover _ _ CoverLifted{} = CoverClosed

-- | The cover a time later, in milliseconds: lifted, it closes once the
-- mouse has been away from it a while; lifted from the keyboard, it stays
-- while the keyboard is on it.
watchCover :: Word64 -> Nearness -> Keyboard -> Cover -> Cover
watchCover _ _ _ CoverClosed = CoverClosed
watchCover now near keyboard c@(CoverLifted by since)
    | near == Near || (by, keyboard) == (ByKeyboard, KeyboardOnIt) = CoverLifted by now
    | now - since >= awayMs = CoverClosed
    | otherwise = c
    where
        awayMs = 4000
