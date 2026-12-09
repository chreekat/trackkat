-- | The masthead across the top of trackkat's window, with window = haskell:
-- trackkat, its version, and what the last look for a newer one found, or an
-- offer on amber ("TrackKat.UI.Masthead"), with a button to look again or
-- to take the offer.
module TrackKat.Gui.Masthead (makeMasthead) where

import Control.Monad (unless, when)
import Data.Bits ((.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (ptrToIntPtr, wordPtrToPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Graphics.Win32.Control (bS_DEFPUSHBUTTON, bS_PUSHBUTTON)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_ERASEBKGND, wM_PAINT, wM_TIMER)
import Graphics.Win32.Window (WindowClosure, defWindowProc, getClientRect, sW_HIDE, sW_SHOWNA, wS_TABSTOP)
import System.Win32.Types (HANDLE)

import TrackKat.Display (Notice (..), Shown (..))
import TrackKat.Gui.Calls (enableWindow, setFocus, setText, showWindow)
import TrackKat.Gui.Controls (child, control)
import TrackKat.Gui.Kit (Kit, scaled)
import TrackKat.Gui.Paint
import TrackKat.Gui.Shown (snapshot)
import TrackKat.Gui.Tips (Tips, retip, tip)
import TrackKat.Gui.Win32 (dtLeft, wmCtlColorBtn, wmPrintClient)
import TrackKat.UI.Masthead
import TrackKat.UI.Window (contentWidth)

foreign import ccall unsafe "windows.h GetFocus" c_GetFocus :: IO HWND

-- | The masthead, across the top of a window, reporting what fails in it;
-- Check for updates asks with the first action given, and the offer's
-- button with the second. Left is a Windows error code.
makeMasthead :: Kit -> (String -> IO ()) -> Tips -> IO () -> IO () -> HWND -> IO (Either Int HWND)
makeMasthead kit report tips check offer window = do
    -- The brushes behind its buttons' rounded corners, for the life of the
    -- process.
    quiet <- solidBrush stripColour
    offering <- solidBrush offerColour
    showing <- newIORef Nothing
    makeGroup
        kit
        report
        "The masthead"
        "trackkat_strip"
        Unfilled
        window
        (0, 0, contentWidth, mastheadHeight)
        (mastheadProc kit tips check offer quiet offering showing)

-- | The masthead's height, at 96 dpi.
mastheadHeight :: Int
mastheadHeight = 40

-- | What the masthead and its buttons show.
data Showing = Showing MastheadSays (Maybe Notice) CheckButton
    deriving (Eq)

mastheadProc :: Kit -> Tips -> IO () -> IO () -> HANDLE -> HANDLE -> IORef (Maybe Showing) -> WindowClosure
mastheadProc kit tips check offer quiet offering showing w msg wp lp
    | msg == wM_CREATE = do
        build kit tips w
        update
        everyRefresh w
        pure 0
    | msg == wM_TIMER = update >> pure 0
    | msg == wM_COMMAND = do
        let ident = fromIntegral (wp .&. 0xFFFF)
        when (ident == checkId) check
        when (ident == offerId) offer
        pure 0
    | msg == wM_ERASEBKGND = pure 1
    | msg == wM_PAINT = do
        painted kit w (paintIn w)
        pure 0
    -- Behind the buttons' rounded corners.
    | msg == wmPrintClient = paintIn w (Canvas kit (wordPtrToPtr (fromIntegral wp))) >> pure 0
    | msg == wmCtlColorBtn = do
        s <- snapshot
        let brush = case mastheadSays s of SaysOffer _ -> offering; _ -> quiet
        pure (fromIntegral (ptrToIntPtr brush))
    | otherwise = defWindowProc (Just w) msg wp lp
    where
        update = do
            s <- snapshot
            ms <- (`div` 1000000) <$> getMonotonicTimeNSec
            let now = Showing (mastheadSays s) (shownOffer s) (checkButton ms s)
            before <- readIORef showing
            unless (before == Just now) $ do
                writeIORef showing (Just now)
                redraw w
                let CheckButton label clickable = checkButton ms s
                checkControl <- child w checkId
                setText checkControl label
                enableWindow checkControl (clickable == Clickable)
                offerControl <- child w offerId
                setText offerControl (maybe "" noticeButton (shownOffer s))
                -- The keyboard follows the button shown.
                focus <- c_GetFocus
                let (shown, hidden) = case shownOffer s of
                        Just _ -> (offerControl, checkControl)
                        Nothing -> (checkControl, offerControl)
                showWindow shown (fromIntegral sW_SHOWNA)
                showWindow hidden (fromIntegral sW_HIDE)
                when (focus == hidden) (setFocus shown)
                retip tips w (mastheadTip s)

checkId, offerId :: Int
checkId = 401
offerId = 402

-- | Check for updates, and the offer's button in its place, hidden, with
-- their help and the masthead's.
build :: Kit -> Tips -> HWND -> IO ()
build kit tips w = do
    tip tips w ""
    checkControl <-
        control
            kit
            w
            "BUTTON"
            "Check for updates"
            (wS_TABSTOP .|. bS_PUSHBUTTON)
            (contentWidth - 10 - 130, 8, 130, 24)
            checkId
            UiFont
    tip tips checkControl "Look for a newer version now, and fetch it if there is one"
    offerControl <-
        control
            kit
            w
            "BUTTON"
            ""
            (wS_TABSTOP .|. bS_DEFPUSHBUTTON)
            (contentWidth - 10 - fromIntegral buttonWidth, 7, fromIntegral buttonWidth, 26)
            offerId
            UiFont
    tip tips offerControl "trackkat restarts in a moment; games keep their head tracking"
    showWindow offerControl (fromIntegral sW_HIDE)

paintIn :: HWND -> Canvas -> IO ()
paintIn w dc = do
    (_, _, right, bottom) <- getClientRect w
    paint dc (fromIntegral right) (fromIntegral bottom) =<< snapshot

-- | trackkat, its version and what the last look found; or, with an offer,
-- the offer, on amber. The button at the right is a child of its own.
paint :: Canvas -> CInt -> CInt -> Shown -> IO ()
paint dc w h shown = do
    let says = mastheadSays shown
        offer = case says of SaysOffer _ -> True; _ -> False
    fillRect dc (0, 0, fromIntegral w, fromIntegral h) (if offer then offerColour else stripColour)
    -- A line of one pixel along the bottom.
    fillRect dc (0, fromIntegral (h - 1), fromIntegral w, fromIntegral h) (if offer then offerEdge else stripEdge)
    let size = s 16
    icon <- resourceIcon programIcon size
    drawIcon dc icon (s 10) ((h - size) `div` 2) size
    let x0 = s 10 + size + s 8
    name <- textWidth dc BoldFont "trackkat"
    textAt dc BoldFont (RGB 27 27 27) (x0, 0, name, h) dtLeft "trackkat"
    let version = mastheadVersion shown
        x1 = x0 + name + s 8
    versionWidth <- textWidth dc UiFont version
    textAt dc UiFont (RGB 85 85 85) (x1, 0, versionWidth, h) dtLeft version
    let x = x1 + versionWidth + s 12
        right = w - s (buttonWidth + 20)
    when (right > x) $ case says of
        SaysOffer text -> do
            -- On one line or two, in the smaller font if it needs more.
            tall <- textHeight dc UiFont Wrapped (right - x) text
            let font = if tall > h - s 8 then SmallFont else UiFont
            th <- min (h - s 4) <$> textHeight dc font Wrapped (right - x) text
            textIn dc font offerText Wrapped (x, (h - th) `div` 2, right - x, th) text
        SaysStatus verdict text -> do
            x' <- case verdict of
                Good -> do
                    let cy = h `div` 2
                    polyline dc Solid (s 2) goodColour [(x + s 1, cy), (x + s 4, cy + s 3), (x + s 10, cy - s 4)]
                    pure (x + s 15)
                Plain -> pure x
            textAt
                dc
                UiFont
                (case verdict of Good -> goodColour; Plain -> RGB 85 85 85)
                (x', 0, right - x', h)
                dtLeft
                text
        SaysNothing -> pure ()
    where
        s = scaled (canvasKit dc)

-- As cbits/gui.c's STRIP_BUTTON_W and C_ colours.
buttonWidth :: CInt
buttonWidth = 150

stripColour, stripEdge, offerColour, offerEdge, offerText, goodColour :: Colour
stripColour = RGB 228 228 228
stripEdge = RGB 207 207 207
offerColour = RGB 255 244 214
offerEdge = RGB 230 207 138
offerText = RGB 106 75 0
goodColour = RGB 46 107 52
