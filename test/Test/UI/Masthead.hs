-- | What the masthead across the top of the window says.
module Test.UI.Masthead (tests) where

import Test.Tasty (TestTree)

import Test.Check (check, group)
import TrackKat.Display (Notice (..), Shown (..), UpdateButton (..), UpdateCheck (..), UpdateStatus (..), nothingShown)
import TrackKat.UI.Masthead

tests :: TestTree
tests = group "Masthead" $ do
    let quiet = nothingShown{shownVersion = "0.1.151 (4f2a9c1)"}
    check "the version is the build's number, its commit left to the title" $
        map (mastheadVersion . (\v -> quiet{shownVersion = v})) ["0.1.151 (4f2a9c1)", "development build"]
            == ["0.1.151", "development build"]
    check "before any look for a newer version, it says nothing more" $
        mastheadSays quiet == SaysNothing
    check "up to date is good news; anything else is plain" $
        map
            (\s -> mastheadSays quiet{shownStatus = Just s})
            [UpToDate "Up to date (0.1.151).", UpdateNote "Can't look: no network."]
            == [SaysStatus Good "Up to date (0.1.151).", SaysStatus Plain "Can't look: no network."]
    check "a look running says so, whatever the last one found" $
        mastheadSays quiet{shownCheck = CheckRunning, shownStatus = Just (UpToDate "Up to date (0.1.151).")}
            == SaysStatus Plain "Checking\8230"
    check "an offer is all it says" $
        mastheadSays
            quiet{shownOffer = Just (Notice "0.1.152 is ready." "Restart to update" Nothing), shownCheck = CheckRunning}
            == SaysOffer "0.1.152 is ready."
    let updatable = quiet{shownUpdateButton = UpdateButtonEnabled}
    check "Check for updates can be clicked only for a copy that updates itself, and no look running" $
        map
            (checkButton 0)
            [updatable, quiet, updatable{shownCheck = CheckRunning}]
            == [ CheckButton "Check for updates" Clickable
               , CheckButton "Check for updates" Unclickable
               , CheckButton "Checking\8230" Unclickable
               ]
    check "Check for updates can be clicked again a minute after a look ends" $
        map (\now -> checkButton now updatable{shownLookEnded = Just 5000}) [5000, 64999, 65000]
            == map (CheckButton "Check for updates") [Unclickable, Unclickable, Clickable]
    check "its help is about the offer, when it makes one" $
        map
            (\o -> mastheadTip quiet{shownOffer = o})
            [ Nothing
            , Just (Notice "0.1.152 is ready." "Restart to update" (Just "Restart to update"))
            , Just (Notice "Install trackkat?" "Install" Nothing)
            ]
            == [ "trackkat's version, and what the last look for a newer one found"
               , "A newer version is fetched: restart to use it now, or it starts next time"
               , "Installed, trackkat starts from the Start menu and keeps itself up to date"
               ]
