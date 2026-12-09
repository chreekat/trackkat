-- | The aids to the response, in its box under the curves
-- ("TrackKat.Gui.Response"), with window = haskell: smoothing and how it is
-- tuned, how leaning moves the view, ignoring still lights, and which
-- tracker runs.
module TrackKat.Gui.Aids (makeAids) where

import Data.Bits ((.&.))
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (wordPtrToPtr)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_HSCROLL)
import Graphics.Win32.Window (WindowClosure, defWindowProc)

import TrackKat.Gui.Calls (enableWindow, pointerParam)
import TrackKat.Gui.Controls
import TrackKat.Gui.Kit (Kit)
import TrackKat.Gui.Paint (Background (..), Colour (..), Font (..), labelColours, makeGroup)
import TrackKat.Gui.Settings
import TrackKat.Gui.Tips (makeTips, tip)
import TrackKat.Gui.Win32 (ssEtchedHorz, wmCtlColorStatic)
import TrackKat.UI.Settings (Check (..), Toggle (..), toggleChecked)

foreign import ccall unsafe "windows.h GetDlgCtrlID" c_GetDlgCtrlID :: HWND -> IO CInt

-- | The aids, in the response's window, reporting what fails in them. Left
-- is a Windows error code.
makeAids :: Kit -> (String -> IO ()) -> Settings -> HWND -> IO (Either Int HWND)
makeAids kit report settings response =
    -- Under the curves, at 96 dpi.
    makeGroup kit report "The aids" "trackkat_aids" ButtonFace response (2, 172, 696, 56) (aidsProc kit settings)

aidsProc :: Kit -> Settings -> WindowClosure
aidsProc kit settings w msg wp lp
    | msg == wM_CREATE = build kit settings w >> pure 0
    | msg == wM_COMMAND = do
        let ident = fromIntegral (wp .&. 0xFFFF)
        if ident == switchId smoothing
            then valueShown (switchField w smoothing) >>= tune w >> changed settings 1 (switchSetting smoothing)
            else mapM_ (changed settings 1 . switchSetting) [sw | sw <- switches, switchId sw == ident]
        pure 0
    | msg == wM_HSCROLL = do
        ident <- c_GetDlgCtrlID control'
        case [sl | sl <- sliders, sliderId sl == fromIntegral ident] of
            sl : _ -> do
                let f = sliderField w sl
                valueShown f >>= showValue f
                changed settings 500 (sliderSetting sl)
            [] -> pure ()
        pure 0
    | msg == wmCtlColorStatic = do
        ident <- c_GetDlgCtrlID control'
        if ident == aidsId
            then pointerParam <$> labelColours (RGB 107 107 107) (wordPtrToPtr (fromIntegral wp))
            else defWindowProc (Just w) msg wp lp
    | otherwise = defWindowProc (Just w) msg wp lp
    where
        control' = wordPtrToPtr (fromIntegral lp)

-- | The smoothing setting, its tuning enabled with it.
smoothingField :: HWND -> Field
smoothingField w = f{showValue = \v -> showValue f v >> tune w v}
    where
        f = switchField w smoothing

-- | Enable the sliders tuning smoothing, or not, for its value.
tune :: HWND -> String -> IO ()
tune w value = mapM_ (\sl -> child w (sliderId sl) >>= (`enableWindow` on)) sliders
    where
        on = toggleChecked (switchToggle smoothing) value == Checked

smoothing :: Switch
smoothing =
    Switch
        401
        "smoothing"
        (Toggle "on" "off" Checked)
        "Smoothing"
        (58, 8, 90, 22)
        "Calm the view while your head is still, for a little lag when you move"

sliders :: [Slider]
sliders =
    [ Slider 402 403 "steadiness" "Steadiness" (158, 8, 66) "Raise it if the view jitters while you are still; lower it if it feels floaty"
    , Slider 404 405 "responsiveness" "Responsiveness" (384, 8, 94) "Raise it if the view lags behind your head; lower it if slow moves jitter"
    ]

switches :: [Switch]
switches =
    [ Switch 406 "lean" (Toggle "view" "screen" Checked) "Lean follows the view" (58, 34, 160, 22) "On, leaning follows where you look; off, it moves you the same way always"
    , Switch 407 "ignore lights" (Toggle "on" "off" Unchecked) "Ignore still lights" (234, 34, 140, 22) "Learn bright lights that stay put, such as a lamp, and ignore them"
    , Switch 408 "tracker" (Toggle "new" "old" Unchecked) "New tracker" (390, 34, 110, 22) "Try the reworked tracking. Uncheck to go back"
    ]

-- | The word Aids, quieter than the rest.
aidsId :: CInt
aidsId = 400

-- | A line along the top, then the aids, with their help, showing their
-- settings.
build :: Kit -> Settings -> HWND -> IO ()
build kit settings w = do
    tips <- makeTips kit w
    _ <- control kit w "STATIC" "" ssEtchedHorz (10, 0, 676, 2) 0 UiFont
    aids <- label kit w "Aids" (10, 8, 44) (fromIntegral aidsId)
    tip tips aids (switchHelp smoothing)
    makeSwitch kit w tips smoothing
    mapM_ (makeSlider kit w tips) sliders
    mapM_ (makeSwitch kit w tips) switches
    addField settings (smoothingField w)
    mapM_ (addField settings . switchField w) switches
    mapM_ (addField settings . sliderField w) sliders
