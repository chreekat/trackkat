{-# LANGUAGE MultiWayIf #-}

-- | The live view across trackkat's window, with window = haskell: the head
-- view in its corner ("TrackKat.UI.HeadView"), which a click switches, and
-- beside it the axes, lights, figures and switches ("TrackKat.UI.Live").
module TrackKat.Gui.Live (makeLive) where

import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr, nullPtr, wordPtrToPtr)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_DRAWITEM, wM_ERASEBKGND, wM_PAINT, wM_SETCURSOR, wM_TIMER)
import Graphics.Win32.Window (WindowClosure, defWindowProc, getClientRect, wS_TABSTOP)
import System.Win32.Types (HANDLE, LPCTSTR)

import TrackKat.Config (HeadView (..), parseHeadView, renderHeadView)
import TrackKat.Gui.Calls (setText)
import TrackKat.Gui.Controls (child, control)
import TrackKat.Gui.Kit (Kit, kitDpi)
import TrackKat.Gui.Paint
import TrackKat.Gui.Settings (Field (..), Settings, addField, changed)
import TrackKat.Gui.Shown (snapshot)
import TrackKat.Gui.Tips (Tips, retip, tip, tipArea)
import TrackKat.Gui.Win32
    ( bnClicked
    , bnDoubleClicked
    , bsOwnerDraw
    , drawItemDC
    , drawItemRect
    , drawItemState
    , drawItemWindow
    , idcHand
    , odsFocus
    , odsNoFocusRect
    , odsSelected
    )
import TrackKat.UI.Draw (Shape (..), scaledAt)
import TrackKat.UI.HeadView
import TrackKat.UI.Live

foreign import ccall unsafe "windows.h SetCursor" c_SetCursor :: HANDLE -> IO HANDLE
foreign import ccall unsafe "windows.h LoadCursorW" c_LoadCursor :: Ptr () -> LPCTSTR -> IO HANDLE
foreign import ccall unsafe "windows.h GetDlgCtrlID" c_GetDlgCtrlID :: HWND -> IO CInt

-- | The live view, on the window's thread.
data Live = Live
    { liveKit :: Kit
    , liveTips :: Tips
    , liveSettings :: Settings
    , press :: Switch -> IO ()
    , viewShown :: IORef HeadView
    , switchesNamed :: IORef [String]
      -- ^ the switches' names as last set, in the order of 'Switch'
    }

-- | The live view, in a window, reporting what fails in it; a switch asks
-- with the action given, and the head view shows and saves the setting
-- @head view@. Left is a Windows error code.
makeLive :: Kit -> (String -> IO ()) -> Tips -> Settings -> (Switch -> IO ()) -> HWND -> IO (Either Int HWND)
makeLive kit report tips settings act window = do
    l <- Live kit tips settings act <$> newIORef VirtualView <*> newIORef []
    -- Under the masthead, at 96 dpi.
    makeGroup
        kit
        report
        "The live view"
        "trackkat_live"
        Unfilled
        window
        (10, 50, fst paneSize, snd paneSize)
        (liveProc l)

liveProc :: Live -> WindowClosure
liveProc l w msg wp lp
    | msg == wM_CREATE = do
        build l w
        everyRefresh w
        pure 0
    | msg == wM_TIMER = do
        s <- snapshot
        let names = map (switchName s) [minBound .. maxBound]
        before <- readIORef (switchesNamed l)
        forM_ (zip3 [minBound .. maxBound] names (map Just before ++ repeat Nothing)) $ \(sw, name, was) ->
            unless (was == Just name) $ do
                c <- child w (switchId sw)
                setText c name
                redraw c
        writeIORef (switchesNamed l) names
        shown <- onScreen w
        when shown $ redraw w >> child w headViewId >>= redraw
        pure 0
    | msg == wM_ERASEBKGND = pure 1
    | msg == wM_PAINT = do
        painted kit w $ \dc -> do
            (_, _, right, bottom) <- getClientRect w
            live <- snapshot
            buffered dc (0, 0, fromIntegral right, fromIntegral bottom) $ \mem ->
                mapM_ (draw mem) (livePane (kitDpi kit) (fromIntegral right, fromIntegral bottom) live)
        pure 0
    | msg == wM_DRAWITEM = do
        let item = wordPtrToPtr (fromIntegral lp)
        ident <- drawItemWindow item >>= c_GetDlgCtrlID
        if
            | ident == fromIntegral headViewId -> readIORef (viewShown l) >>= drawItem kit item . HeadViewControl
            | otherwise -> mapM_ (drawItem kit item . SwitchControl) (switchOf (fromIntegral ident))
        pure 1
    -- A hand over the head view, which a click switches.
    | msg == wM_SETCURSOR = do
        ident <- c_GetDlgCtrlID (wordPtrToPtr (fromIntegral wp))
        if ident == fromIntegral headViewId
            then 1 <$ (c_SetCursor =<< c_LoadCursor nullPtr idcHand)
            else defWindowProc (Just w) msg wp lp
    -- Drawn buttons report a quick second click as a double click.
    | msg == wM_COMMAND && (wp `shiftR` 16 == bnClicked || wp `shiftR` 16 == bnDoubleClicked) = do
        let ident = fromIntegral (wp .&. 0xFFFF)
        if
            | ident == headViewId -> do
                v <- nextView <$> readIORef (viewShown l)
                showView l w v
                changed (liveSettings l) 500 "head view"
            | otherwise -> mapM_ (press l) (switchOf ident)
        pure 0
    | otherwise = defWindowProc (Just w) msg wp lp
    where
        kit = liveKit l

headViewId :: Int
headViewId = 501

switchId :: Switch -> Int
switchId sw = 502 + fromEnum sw

switchOf :: Int -> Maybe Switch
switchOf ident = lookup ident [(switchId sw, sw) | sw <- [minBound .. maxBound]]

-- | The head view, showing the virtual view until the settings say, and the
-- switches under it, with the help for them and the parts drawn around
-- them.
build :: Live -> HWND -> IO ()
build l w = do
    let kit = liveKit l
        tips = liveTips l
    mapM_ (\(ident, (area, help)) -> tipArea tips w ident area help) (zip [2 ..] (paneHelp (kitDpi kit)))
    headView <- control kit w "BUTTON" "" (wS_TABSTOP .|. bsOwnerDraw) headViewPlace headViewId UiFont
    tip tips headView ""
    showView l w VirtualView
    forM_ [minBound .. maxBound] $ \sw -> do
        c <- control kit w "BUTTON" "" (wS_TABSTOP .|. bsOwnerDraw) (switchPlace sw) (switchId sw) UiFont
        tip tips c (switchTip sw)
    addField (liveSettings l) (headViewField l w)

switchTip :: Switch -> String
switchTip RecenterSwitch = "Make the way you face now straight ahead, and clear any trim"
switchTip PauseSwitch = "Hold the view still until pressed again. Lit amber while paused"
switchTip TrimSwitch = "Make the current view the new forward. Recenter to disengage"
switchTip AimSwitch = "Reduced sensitivity for finer control"

-- | Show a view in the head view, naming it for screen readers.
showView :: Live -> HWND -> HeadView -> IO ()
showView l w v = do
    writeIORef (viewShown l) v
    c <- child w headViewId
    setText c (headViewName v)
    retip (liveTips l) c (headViewTip v)
    redraw c

-- | The setting the head view shows.
headViewField :: Live -> HWND -> Field
headViewField l w =
    Field
        { fieldName = "head view"
        , showValue = either (const (pure ())) (showView l w) . parseHeadView
        , valueShown = renderHeadView <$> readIORef (viewShown l)
        }

-- | One of the live view's drawn buttons.
data Control = SwitchControl Switch | HeadViewControl HeadView

-- | A switch or the head view, with a focus rectangle while it has the
-- keyboard. The head view is drawn off screen first, so it doesn't flicker.
drawItem :: Kit -> Ptr () -> Control -> IO ()
drawItem kit item which = do
    dc <- Canvas kit <$> drawItemDC item
    (left, top, right, bottom) <- drawItemRect item
    itemState <- drawItemState item
    let dpi = kitDpi kit
    live <- snapshot
    let focused = itemState .&. odsFocus /= 0 && itemState .&. odsNoFocusRect == 0
        s = scaledAt dpi
        (l, t, r, b) = (fromIntegral left, fromIntegral top, fromIntegral right, fromIntegral bottom)
    case which of
        HeadViewControl view ->
            buffered dc (left, top, right - left, bottom - top) $ \mem ->
                mapM_ (draw mem) $
                    headScene dpi (min (r - l) (b - t)) view live
                        ++ [Focus (s 2, s 2, r - l - s 2, b - t - s 2) | focused]
        SwitchControl sw ->
            mapM_ (draw dc) $
                switchFace dpi (l, t, r, b) (if itemState .&. odsSelected /= 0 then Pressed else Released) live sw
                    ++ [Focus (l + s 4, t + s 4, r - s 4, b - s 4) | focused]
