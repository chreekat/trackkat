{-# LANGUAGE MultiWayIf #-}

-- | The log's line in trackkat's window, with window = haskell: its latest
-- line, and buttons to copy it all or open it in its own window
-- ("TrackKat.Gui.Log").
module TrackKat.Gui.LogLine (makeLogLine) where

import Control.Monad (void)
import Data.Bits ((.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.Ptr (Ptr, nullPtr)
import Graphics.Win32.Control (bS_PUSHBUTTON, sS_NOPREFIX)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_TIMER)
import Graphics.Win32.Window (WindowClosure, defWindowProc, wS_TABSTOP)
import System.Win32.Types (UINT, WPARAM)

import TrackKat.Gui.Calls (raiseWindow, setText)
import TrackKat.Gui.Controls (child, control)
import TrackKat.Gui.Kit (Kit)
import TrackKat.Gui.Log (copyWholeLog)
import TrackKat.Gui.Paint (Font (..), makeGroup)
import TrackKat.Gui.Shown (logBook)
import TrackKat.Gui.Tips (makeTips, tip)
import TrackKat.Gui.Win32 (ssEndEllipsis, ssEtchedFrame)
import TrackKat.UI.Log (Mark, lastLine, since, start)

foreign import ccall unsafe "windows.h SetTimer" c_SetTimer :: HWND -> WPARAM -> UINT -> Ptr () -> IO WPARAM

-- | The log's line, in a window, for a log window, reporting what fails in
-- it. Left is a Windows error code.
makeLogLine :: Kit -> (String -> IO ()) -> HWND -> HWND -> IO (Either Int HWND)
makeLogLine kit report logWindow window = do
    mark <- newIORef start
    -- Between the calibration and the bottom row, at 96 dpi.
    makeGroup kit report "The log's line" "trackkat_log_line" window (10, 804, 700, 36) (lineProc kit logWindow mark)

lineProc :: Kit -> HWND -> IORef Mark -> WindowClosure
lineProc kit logWindow mark w msg wp lp
    | msg == wM_CREATE = do
        build kit w
        -- New lines show as often as the window refreshes.
        _ <- c_SetTimer w 1 33 nullPtr
        pure 0
    | msg == wM_TIMER = do
        (new, now) <- since <$> readIORef mark <*> logBook
        writeIORef mark now
        mapM_ (\l -> child w lineId >>= (`setText` l)) (lastLine new)
        pure 0
    | msg == wM_COMMAND = do
        let ident = fromIntegral (wp .&. 0xFFFF)
        if
            | ident == copyId -> copyWholeLog logWindow
            | ident == openId -> raiseWindow logWindow
            | otherwise -> pure ()
        pure 0
    | otherwise = defWindowProc (Just w) msg wp lp

lineId, copyId, openId :: Int
lineId = 501
copyId = 502
openId = 503

-- | The word Log, its latest line, Copy log and Open log, with their help,
-- in a frame.
build :: Kit -> HWND -> IO ()
build kit w = do
    tips <- makeTips kit w
    let make = control kit w
    title <- make "STATIC" "Log" 0 (10, 10, 30, 18) 0 UiFont
    tip tips title "The log: what trackkat reports"
    line <- make "STATIC" "" (sS_NOPREFIX .|. ssEndEllipsis) (44, 10, 450, 18) lineId MonoFont
    tip tips line "The latest line of the log; Open log shows the rest"
    copy <- make "BUTTON" "Copy log" (wS_TABSTOP .|. bS_PUSHBUTTON) (502, 6, 90, 24) copyId UiFont
    tip tips copy "Copy the whole log, to paste into a bug report"
    open <- make "BUTTON" "Open log" (wS_TABSTOP .|. bS_PUSHBUTTON) (600, 6, 90, 24) openId UiFont
    tip tips open "Open the log, all that trackkat reports, in a window of its own"
    -- Last, beneath the rest.
    void (make "STATIC" "" ssEtchedFrame (0, 0, 700, 36) 0 UiFont)
