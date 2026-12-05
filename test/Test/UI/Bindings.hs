-- | How a binding list's box shows the list.
module Test.UI.Bindings (tests) where

import Test.Tasty (TestTree)

import Test.Check (check, group)
import TrackKat.UI.Bindings

tests :: TestTree
tests = group "Binding lists" $ do
    check "a list shows one binding to a line" $
        listToBox "F7, Ctrl+Shift+R,   Mouse 4" == "F7\r\nCtrl+Shift+R\r\nMouse 4"
    check "a box's lines and commas separate bindings, trimmed of spaces and blank ones" $
        boxToList " F7 \r\n\r\nCtrl+R,\tMouse 4\t,\nJoystick 1 button 2\n" == "F7, Ctrl+R, Mouse 4, Joystick 1 button 2"
    check "an empty box is an empty list" $
        map boxToList ["", " \r\n, "] == ["", ""]
    check "a binding is added at the end, unless the list has it in any case" $
        [withBinding "F7" "", withBinding "Ctrl+R" "F7\r\nMouse 4", withBinding "ctrl+r" "F7, Ctrl+R"]
            == [Just "F7", Just "F7, Mouse 4, Ctrl+R", Nothing]
