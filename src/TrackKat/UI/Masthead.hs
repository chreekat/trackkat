-- | What the masthead across the top of trackkat's window says. It is drawn by
-- "TrackKat.Gui.Masthead".
module TrackKat.UI.Masthead
    ( mastheadVersion
    , MastheadSays (..)
    , Verdict (..)
    , mastheadSays
    , mastheadTip
    , CheckButton (..)
    , Clickable (..)
    , checkButton
    )
where

import Data.List (isPrefixOf)
import Data.Word (Word64)

import TrackKat.Display (Notice (..), Shown (..), UpdateButton (..), UpdateCheck (..), UpdateStatus (..))

-- | The build's number, leaving its commit to the title and the log window.
mastheadVersion :: Shown -> String
mastheadVersion s = go (shownVersion s)
    where
        go v@(c : rest)
            | " (" `isPrefixOf` v = ""
            | otherwise = c : go rest
        go [] = []

-- | What the masthead says after the version.
data MastheadSays
    = -- | on amber, in place of anything else
      SaysOffer String
    | SaysStatus Verdict String
    | SaysNothing
    deriving (Eq, Show)

-- | Whether a status is good news, shown in green with a tick.
data Verdict = Good | Plain
    deriving (Eq, Show)

mastheadSays :: Shown -> MastheadSays
mastheadSays s = case (shownOffer s, shownCheck s, shownStatus s) of
    (Just offer, _, _) -> SaysOffer (noticeText offer)
    (Nothing, CheckRunning, _) -> SaysStatus Plain "Checking\8230"
    (Nothing, CheckIdle, Just (UpToDate t)) -> SaysStatus Good t
    (Nothing, CheckIdle, Just (UpdateNote t)) -> SaysStatus Plain t
    (Nothing, CheckIdle, Nothing) -> SaysNothing

-- | What the masthead's help says: about the offer, when it makes one.
mastheadTip :: Shown -> String
mastheadTip s = case shownOffer s of
    Nothing -> "trackkat's version, and what the last look for a newer one found"
    Just (Notice _ _ (Just _)) -> "A newer version is fetched: restart to use it now, or it starts next time"
    Just (Notice _ _ Nothing) -> "Installed, trackkat starts from the Start menu and keeps itself up to date"

-- | The Check for updates button: what it says, and whether it can be
-- clicked.
data CheckButton = CheckButton String Clickable
    deriving (Eq, Show)

data Clickable = Clickable | Unclickable
    deriving (Eq, Show)

-- | The Check for updates button at a time on 'shownLookEnded''s clock: it
-- can't be clicked while a look runs, nor for a minute after one, so it
-- isn't asked again and again.
checkButton :: Word64 -> Shown -> CheckButton
checkButton now s = CheckButton label clickable
    where
        label = case shownCheck s of
            CheckRunning -> "Checking\8230"
            CheckIdle -> "Check for updates"
        rested = maybe True (\ended -> now >= ended + 60000) (shownLookEnded s)
        clickable
            | shownUpdateButton s == UpdateButtonEnabled && shownCheck s == CheckIdle && rested = Clickable
            | otherwise = Unclickable
