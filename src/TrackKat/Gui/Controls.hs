-- | The standard controls in the groups of the window made in Haskell, and
-- the settings they show. A control is found in its group by its ID.
module TrackKat.Gui.Controls
    ( control
    , label
    , child
    , Switch (..)
    , makeSwitch
    , switchField
    , Slider (..)
    , makeSlider
    , sliderField
    )
where

import Control.Monad (forM_)
import Data.Bits (shiftL, (.|.))
import Foreign.C.Types (CInt (..))
import Graphics.Win32.Control (bS_AUTOCHECKBOX)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_SETFONT)
import Graphics.Win32.Window (wS_CHILD, wS_CLIPSIBLINGS, wS_EX_CLIENTEDGE, wS_TABSTOP, wS_VISIBLE)
import System.Win32.Types (DWORD)

import TrackKat.Gui.Calls (createWindow, pointerParam, send, setText)
import TrackKat.Gui.Kit (Kit, fontHandle, scaled)
import TrackKat.Gui.Settings (Field (..))
import TrackKat.Gui.Tips (Tips, tip)
import TrackKat.Gui.Win32
import TrackKat.UI.Draw (Font (..))
import TrackKat.UI.Settings (Check (..), Toggle, sliderPosition, sliderRange, toggleChecked, toggleValue)

foreign import ccall unsafe "windows.h GetDlgItem" c_GetDlgItem :: HWND -> CInt -> IO HWND

-- | A visible control in a window, of a class, text and style, at x, y,
-- w, h at 96 dpi, with an ID and a font; an edit box sunken.
control :: Kit -> HWND -> String -> String -> DWORD -> (Int, Int, Int, Int) -> Int -> Font -> IO HWND
control kit parent cls text style (x, y, w, h) ident font = do
    c <-
        createWindow
            (if cls == "EDIT" then wS_EX_CLIENTEDGE else 0)
            cls
            text
            (wS_CHILD .|. wS_VISIBLE .|. wS_CLIPSIBLINGS .|. style)
            (s x, s y, s w, s h)
            (Just parent)
            ident
    _ <- send c wM_SETFONT (pointerParam (fontHandle kit font)) 0
    pure c
    where
        s = scaled kit . fromIntegral

-- | A line of text in a window, of a width at 96 dpi, level with the
-- words of a check box at x, y, with an ID.
label :: Kit -> HWND -> String -> (Int, Int, Int) -> Int -> IO HWND
label kit parent text (x, y, w) ident = control kit parent "STATIC" text 0 (x, y + 3, w, 20) ident UiFont

-- | The control of an ID in a window.
child :: HWND -> Int -> IO HWND
child w ident = c_GetDlgItem w (fromIntegral ident)

-- | A check box showing a setting.
data Switch = Switch
    { switchId :: Int
    , switchSetting :: String
    , switchToggle :: Toggle
    , switchWords :: String
    , switchPlace :: (Int, Int, Int, Int)
      -- ^ x, y, w, h at 96 dpi
    , switchHelp :: String
    }

-- | Make a switch's check box in a window, with its help.
makeSwitch :: Kit -> HWND -> Tips -> Switch -> IO ()
makeSwitch kit w tips sw = do
    box <-
        control kit w "BUTTON" (switchWords sw) (wS_TABSTOP .|. bS_AUTOCHECKBOX) (switchPlace sw) (switchId sw) UiFont
    tip tips box (switchHelp sw)

-- | The setting a switch made in a window shows.
switchField :: HWND -> Switch -> Field
switchField w sw =
    Field
        { fieldName = switchSetting sw
        , showValue = \v ->
            box >>= \b ->
                () <$ send b bmSetCheck (case toggleChecked toggle v of Checked -> bstChecked; Unchecked -> 0) 0
        , valueShown =
            box >>= \b ->
                (\c -> toggleValue toggle (if c == bstChecked then Checked else Unchecked)) . fromIntegral
                    <$> send b bmGetCheck 0 0
        }
    where
        box = child w (switchId sw)
        toggle = switchToggle sw

-- | A trackbar showing a setting, between its words and its value.
data Slider = Slider
    { sliderId :: Int
    , sliderValueId :: Int
      -- ^ that of the label showing its position
    , sliderSetting :: String
    , sliderWords :: String
    , sliderPlace :: (Int, Int, Int)
      -- ^ x, y and its words' width at 96 dpi
    , sliderHelp :: String
    }

-- | Make a slider in a window, with its help.
makeSlider :: Kit -> HWND -> Tips -> Slider -> IO ()
makeSlider kit w tips sl = do
    let (x, y, wordsWidth) = sliderPlace sl
        right = x + wordsWidth
        (least, greatest) = sliderRange
    title <- label kit w (sliderWords sl) (x, y, wordsWidth) 0
    bar <- control kit w trackbarClass "" (wS_TABSTOP .|. tbsNoTicks) (right, y - 4, 120, 26) (sliderId sl) UiFont
    _ <- send bar tbmSetRange 0 (fromIntegral (greatest `shiftL` 16 .|. least))
    _ <- send bar tbmSetPageSize 0 5
    value <- label kit w "" (right + 122, y, 30) (sliderValueId sl)
    forM_ [title, bar, value] (\c -> tip tips c (sliderHelp sl))

-- | The setting a slider made in a window shows, its value as its position.
sliderField :: HWND -> Slider -> Field
sliderField w sl =
    Field
        { fieldName = sliderSetting sl
        , showValue = \v -> forM_ (sliderPosition v) $ \p -> do
            _ <- bar >>= \b -> send b tbmSetPos 1 (fromIntegral p)
            child w (sliderValueId sl) >>= (`setText` show p)
        , valueShown = bar >>= \b -> show <$> send b tbmGetPos 0 0
        }
    where
        bar = child w (sliderId sl)
