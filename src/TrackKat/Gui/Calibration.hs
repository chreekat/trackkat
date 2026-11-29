{-# LANGUAGE MultiWayIf #-}

-- | The calibration in trackkat's window, with window = haskell: what
-- trackkat has learned, and under a cover ("TrackKat.UI.Cover") the buttons
-- that change it.
module TrackKat.Gui.Calibration (makeCalibration) where

import Control.Monad (when)
import Data.Bits ((.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word64)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr, wordPtrToPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Graphics.Win32.Control (bS_PUSHBUTTON, sS_NOPREFIX)
import Graphics.Win32.GDI.Types (HWND, POINT, allocaPOINT, peekPOINT)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_DRAWITEM, wM_TIMER)
import Graphics.Win32.Window (WindowClosure, defWindowProc, getWindowRect, sW_HIDE, sW_SHOWNA, wS_TABSTOP)
import System.Win32.Types (BOOL, UINT)

import TrackKat.Display (Shown (..))
import TrackKat.Gui.Calls (moveWindow, pointerParam, setFocus, setText, showWindow)
import TrackKat.Gui.Controls (child, control)
import TrackKat.Gui.Kit (Kit, scaled)
import TrackKat.Gui.Paint
import TrackKat.Gui.Shown (snapshot)
import TrackKat.Gui.Tips (makeTips, tip)
import TrackKat.Gui.Win32 (bsOwnerDraw, drawItemDC, drawItemRect, drawItemState, drawItemWindow, dtLeft, odsFocus, odsNoFocusRect, odsSelected, ssEtchedFrame, ssOwnerDraw, wmCtlColorStatic)
import TrackKat.UI.Cover
import TrackKat.UI.Draw (Shape (..))

foreign import ccall unsafe "windows.h GetDlgCtrlID" c_GetDlgCtrlID :: HWND -> IO CInt
foreign import ccall unsafe "windows.h GetFocus" c_GetFocus :: IO HWND
foreign import ccall unsafe "windows.h GetCursorPos" c_GetCursorPos :: Ptr POINT -> IO BOOL
foreign import ccall unsafe "windows.h GetAncestor" c_GetAncestor :: HWND -> UINT -> IO HWND
foreign import ccall unsafe "windows.h IsWindowVisible" c_IsWindowVisible :: HWND -> IO BOOL
foreign import ccall unsafe "windows.h IsIconic" c_IsIconic :: HWND -> IO BOOL

-- | The calibration, in a window, reporting what fails in it; Calibrate
-- now asks with the first action given, and Clear calibration with the
-- second. Left is a Windows error code.
makeCalibration :: Kit -> (String -> IO ()) -> IO () -> IO () -> HWND -> IO (Either Int HWND)
makeCalibration kit report calibrate clear window = do
    cover <- newIORef closedCover
    shown <- newIORef ""
    -- Between the response and the log's line, at 96 dpi.
    makeGroup kit report "The calibration" "trackkat_calibration" window (10, 746, 700, 58) (calibrationProc kit calibrate clear cover shown)

calibrationProc :: Kit -> IO () -> IO () -> IORef Cover -> IORef String -> WindowClosure
calibrationProc kit calibrate clear cover shown w msg wp lp
    | msg == wM_CREATE = do
        build kit w
        place kit w closedCover
        everyRefresh w
        pure 0
    | msg == wM_TIMER = do
        said <- shownCalibration <$> snapshot
        before <- readIORef shown
        when (said /= before) $ child w textId >>= (`setText` said) >> writeIORef shown said
        c <- readIORef cover
        when (isLifted c) $ do
            next <- watchCover <$> now <*> nearness kit w <*> keyboard w <*> pure c
            set next
        pure 0
    | msg == wM_COMMAND = do
        let ident = fromIntegral (wp .&. 0xFFFF)
        if
            | ident == coverId -> do
                -- Pressed without the mouse over it, it was from the keyboard.
                over <- mouseIn [coverId] 0 w
                let by = if over == Near then ByMouse else ByKeyboard
                pressCover by <$> now <*> readIORef cover >>= set
            | ident == calibrateId -> calibrate >> set closedCover
            | ident == clearId -> clear >> set closedCover
            | otherwise -> pure ()
        pure 0
    | msg == wM_DRAWITEM = do
        let item = wordPtrToPtr (fromIntegral lp)
        ident <- drawItemWindow item >>= c_GetDlgCtrlID
        if
            | ident == fromIntegral coverId -> readIORef cover >>= drawCover kit item
            | ident == fromIntegral titleId -> drawTitle kit item
            | otherwise -> pure ()
        pure 1
    | msg == wmCtlColorStatic = do
        ident <- c_GetDlgCtrlID (wordPtrToPtr (fromIntegral lp))
        if ident == fromIntegral textId
            then pointerParam <$> labelColours (RGB 95 95 95) (wordPtrToPtr (fromIntegral wp))
            else defWindowProc (Just w) msg wp lp
    | otherwise = defWindowProc (Just w) msg wp lp
  where
    set next = do
        before <- readIORef cover
        writeIORef cover next
        when (isLifted before /= isLifted next) (place kit w next)

-- | The time, in milliseconds.
now :: IO Word64
now = (`div` 1000000) <$> getMonotonicTimeNSec

titleId, textId, coverId, calibrateId, clearId, frameId :: Int
titleId = 601
textId = 602
coverId = 603
calibrateId = 604
clearId = 605
frameId = 606

-- | The calibration's title and what it says, the cover, the buttons under
-- it and the frame they sit in, with their help.
build :: Kit -> HWND -> IO ()
build kit w = do
    tips <- makeTips kit w
    let make = control kit w
        calibrationTip = "What trackkat has learned: how the camera is tipped, where your neck pivots"
    title <- make "STATIC" "Calibration \183 learned as you play" ssOwnerDraw (12, 2, 436, 18) titleId UiFont
    tip tips title calibrationTip
    text <- make "STATIC" "" sS_NOPREFIX (12, 21, 436, 32) textId SmallFont
    tip tips text calibrationTip
    coverButton <- make "BUTTON" "" (wS_TABSTOP .|. bsOwnerDraw) (460, 6, 230, 38) coverId UiFont
    tip tips coverButton "Covers Calibrate now and Clear calibration against mistakes; click to lift"
    calibrateButton <- make "BUTTON" "Calibrate now" (wS_TABSTOP .|. bS_PUSHBUTTON) (468, 22, 104, 26) calibrateId UiFont
    tip tips calibrateButton "Click, then turn your head left and right for five seconds, to learn level"
    clearButton <- make "BUTTON" "Clear calibration" (wS_TABSTOP .|. bS_PUSHBUTTON) (576, 22, 106, 26) clearId UiFont
    tip tips clearButton "Forget what trackkat has learned; it learns again as you turn your head"
    -- Last, beneath the rest.
    () <$ make "STATIC" "" ssEtchedFrame (460, 14, 230, 40) frameId UiFont

-- | Put the cover where it is, lifted to a strip to close it by or closed
-- over the buttons, and name it for what pressing it does. The keyboard on
-- a button it closes over goes to it.
place :: Kit -> HWND -> Cover -> IO ()
place kit w c = do
    coverButton <- child w coverId
    buttons <- mapM (child w) [calibrateId, clearId]
    frame <- child w frameId
    focus <- c_GetFocus
    let s = scaled kit
    moveWindow coverButton (s 460, s (if lifted then 0 else 6), s 230, s (if lifted then 16 else 38))
    mapM_ (\c' -> showWindow c' (fromIntegral (if lifted then sW_SHOWNA else sW_HIDE))) (frame : buttons)
    setText coverButton (if lifted then "Close the cover" else "Lift the cover over Calibrate now and Clear calibration")
    when (not lifted && focus `elem` buttons) (setFocus coverButton)
  where
    lifted = isLifted c

-- | Whether the mouse is within a margin of some of a window's controls,
-- over the window shown.
mouseIn :: [Int] -> CInt -> HWND -> IO Nearness
mouseIn idents margin w = do
    rects <- mapM (\i -> child w i >>= getWindowRect) idents
    let (l, t, r, b) = foldr1 union rects
        union (l1, t1, r1, b1) (l2, t2, r2, b2) = (min l1 l2, min t1 t2, max r1 r2, max b1 b2)
        m = fromIntegral margin
    root <- c_GetAncestor w gaRoot
    shown <- (&&) <$> c_IsWindowVisible root <*> (not <$> c_IsIconic root)
    at <- allocaPOINT $ \p -> do
        ok <- c_GetCursorPos p
        if ok then Just <$> peekPOINT p else pure Nothing
    pure $ case at of
        Just (x, y) | shown && x >= l - m && x < r + m && y >= t - m && y < b + m -> Near
        _ -> Away
  where
    gaRoot = 2

-- | Near: within a margin of the cover and what it covers.
nearness :: Kit -> HWND -> IO Nearness
nearness kit = mouseIn [coverId, frameId] (scaled kit 8)

keyboard :: HWND -> IO Keyboard
keyboard w = do
    focus <- c_GetFocus
    mine <- mapM (child w) [coverId, calibrateId, clearId]
    pure (if focus `elem` mine then KeyboardOnIt else KeyboardElsewhere)

-- | The cover: grey, hatched, hinged at its heavier edge, and labelled with
-- what it covers; lifted, a strip to close it by.
drawCover :: Kit -> Ptr () -> Cover -> IO ()
drawCover kit item c = do
    dc <- Canvas kit <$> drawItemDC item
    (l, t, r, b) <- drawItemRect item
    st <- drawItemState item
    let s = scaled kit
        lifted = isLifted c
        face = RGB 226 226 226
    fillRect dc (edge l t r b) face
    hatch dc (edge l t r b) (RGB 204 204 204)
    draw dc (Frame (RGB 180 180 180) (edge l t r b))
    fillRect dc (if lifted then edge l (b - s 3) r b else edge l t r (t + s 3)) (RGB 160 160 160)
    let text = if lifted then "close" else "Calibrate \183 Clear"
    (tw, th) <- textSize dc SmallFont text
    let shift = if st .&. odsSelected /= 0 then s 1 else 0
        chevron = s 8
        gap = s 5
        total = chevron + gap + tw
        x = (l + r - total) `div` 2 + shift
        cy = (t + b) `div` 2 + (if lifted then -(s 1) else s 1) + shift
        up = if lifted then -1 else 1
    -- A patch of the face behind the label, so the hatching doesn't cross it.
    fillRect dc (edge (x - s 4) (cy - th `div` 2) (x + total + s 4) (cy - th `div` 2 + th)) face
    polyline dc Solid (max 1 (s 3 `div` 2)) (RGB 102 102 102) [(x, cy + up * s 2), (x + chevron `div` 2, cy - up * s 2), (x + chevron, cy + up * s 2)]
    textAt dc SmallFont (RGB 85 85 85) (x + chevron + gap, cy - th `div` 2, tw + s 2, th) dtLeft text
    -- Inside the edges, clear of the hinge.
    when (st .&. odsFocus /= 0 && st .&. odsNoFocusRect == 0) $
        draw dc (Focus (if lifted then edge (l + s 2) (t + s 2) (r - s 2) (b - s 4) else edge (l + s 2) (t + s 4) (r - s 2) (b - s 2)))
  where
    edge :: (Integral a, Num n) => a -> a -> a -> a -> (n, n, n, n)
    edge a b' c' d = (fromIntegral a, fromIntegral b', fromIntegral c', fromIntegral d)

-- | The calibration's title, bold then plain.
drawTitle :: Kit -> Ptr () -> IO ()
drawTitle kit item = do
    dc <- Canvas kit <$> drawItemDC item
    (l, t, r, b) <- drawItemRect item
    fillFace dc (fromIntegral l, fromIntegral t, fromIntegral r, fromIntegral b)
    x <- run dc BoldFont (RGB 74 74 74) 0 b "Calibration"
    () <$ run dc UiFont (RGB 95 95 95) x b " \183 learned as you play"
  where
    -- Text on one line from x, down a height, returning where it ends.
    run dc font colour x h text = do
        w <- textWidth dc font text
        textAt dc font colour (x, 0, w, h) dtLeft text
        pure (x + w)
