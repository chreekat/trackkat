-- | The cover over the calibration's buttons.
module Test.UI.Cover (tests) where

import Test.Tasty (TestTree)

import Test.Check (check, group)
import TrackKat.UI.Cover

tests :: TestTree
tests = group "Cover" $ do
    let lifted by = pressCover by 1000 closedCover
        later ms near keyboard = watchCover (1000 + ms) near keyboard
    check "pressing the cover lifts it, and pressing it lifted closes it" $
        isLifted (lifted ByMouse) && not (isLifted (pressCover ByMouse 2000 (lifted ByMouse)))
    check "the lifted cover closes once the mouse has been away from it four seconds" $
        isLifted (later 3999 Away KeyboardElsewhere (lifted ByMouse))
            && not (isLifted (later 4000 Away KeyboardElsewhere (lifted ByMouse)))
    check "the mouse coming near puts off its closing" $
        isLifted (later 7000 Away KeyboardElsewhere (later 3500 Near KeyboardElsewhere (lifted ByMouse)))
    check "lifted from the keyboard, it stays while the keyboard is on it, and only then" $
        isLifted (later 60000 Away KeyboardOnIt (lifted ByKeyboard))
            && not (isLifted (later 60000 Away KeyboardOnIt (lifted ByMouse)))
            && isLifted (later 6999 Away KeyboardElsewhere (later 3000 Away KeyboardOnIt (lifted ByKeyboard)))
            && not (isLifted (later 7000 Away KeyboardElsewhere (later 3000 Away KeyboardOnIt (lifted ByKeyboard))))
