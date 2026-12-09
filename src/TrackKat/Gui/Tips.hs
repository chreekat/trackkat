-- | Help shown when the mouse rests on a control, in the windows made in
-- Haskell.
module TrackKat.Gui.Tips
    ( Tips
    , makeTips
    , tip
    , retip
    , tipArea
    )
where

import Control.Monad (void)
import Data.Bits ((.|.))
import Foreign.C.String (withCWString)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Window (cW_USEDEFAULT, wS_EX_TOPMOST, wS_POPUP)

import TrackKat.Gui.Calls (createWindow, pointerParam, send)
import TrackKat.Gui.Kit (Kit, scaled)
import TrackKat.Gui.Win32
    ( Tool (..)
    , ttdtAutoPop
    , ttmAddTool
    , ttmSetDelayTime
    , ttmSetMaxTipWidth
    , ttmUpdateTipText
    , ttsAlwaysTip
    , ttsNoPrefix
    , withToolInfo
    )

-- | The tooltips over a window.
data Tips = Tips HWND HWND

-- | Tooltips over a window, the longest wrapped, each shown for half a
-- minute.
makeTips :: Kit -> HWND -> IO Tips
makeTips kit owner = do
    t <-
        createWindow
            wS_EX_TOPMOST
            "tooltips_class32"
            ""
            (wS_POPUP .|. ttsAlwaysTip .|. ttsNoPrefix)
            (d, d, d, d)
            (Just owner)
            0
    _ <- send t ttmSetMaxTipWidth 0 (fromIntegral (scaled kit 360))
    _ <- send t ttmSetDelayTime (fromIntegral ttdtAutoPop) 30000
    pure (Tips t owner)
    where
        d = fromIntegral cW_USEDEFAULT

-- | Show help when the mouse rests on a control; a label needs SS_NOTIFY to
-- notice the mouse.
tip :: Tips -> HWND -> String -> IO ()
tip (Tips t owner) control = addTool t owner (ToolControl control)

-- | Change a control's help.
retip :: Tips -> HWND -> String -> IO ()
retip (Tips t owner) control text =
    withCWString text $ \s -> withToolInfo owner (ToolControl control) s $ \info ->
        void (send t ttmUpdateTipText 0 (pointerParam info))

-- | Show help when the mouse rests on part of a window drawn in Haskell:
-- its left, top, right and bottom in pixels, with an ID of its own among
-- the window's.
tipArea :: Tips -> HWND -> Int -> (Int, Int, Int, Int) -> String -> IO ()
tipArea (Tips t owner) w ident (l, top, r, b) =
    addTool t owner (ToolArea w (fromIntegral ident) (fromIntegral l, fromIntegral top, fromIntegral r, fromIntegral b))

addTool :: HWND -> HWND -> Tool -> String -> IO ()
addTool t owner tool text =
    withCWString text $ \s -> withToolInfo owner tool s $ \info -> void (send t ttmAddTool 0 (pointerParam info))
