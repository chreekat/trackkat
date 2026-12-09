-- | The response in trackkat's window, with window = haskell: in its box,
-- whether changes saved, each axis's curve ("TrackKat.UI.Response"), and the
-- aids under them.
module TrackKat.Gui.Response (makeResponse) where

import Control.Exception (bracket_)
import Control.Monad (forM_, when)
import Data.Bits ((.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (wordPtrToPtr)
import Graphics.Win32.Control (bS_AUTOCHECKBOX, sS_NOPREFIX)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_COMMAND, wM_CREATE, wM_HSCROLL, wM_TIMER)
import Graphics.Win32.Window (WindowClosure, defWindowProc, sW_HIDE, sW_SHOW, wS_TABSTOP)

import TrackKat.Display (Shown (..))
import TrackKat.Gui.Aids (makeAids)
import TrackKat.Gui.Calls (getText, pointerParam, send, setText, showWindow)
import TrackKat.Gui.Controls (child, control, label)
import TrackKat.Gui.Curve (makePlot, refreshPlot, showInPlot)
import TrackKat.Gui.Kit (Kit, kitDpi)
import TrackKat.Gui.Paint
import TrackKat.Gui.Settings (Field (..), Settings, addField, noteChanged, saveSoon)
import TrackKat.Gui.Shown (snapshot)
import TrackKat.Gui.Tips (Tips, makeTips, tip)
import TrackKat.Gui.Win32
import TrackKat.UI.Response

foreign import ccall unsafe "windows.h GetDlgCtrlID" c_GetDlgCtrlID :: HWND -> IO CInt

-- | The response, in a window, its aids among it, reporting what fails in
-- them. Left is a Windows error code.
makeResponse :: Kit -> (String -> IO ()) -> Settings -> HWND -> IO (Either Int HWND)
makeResponse kit report settings window = do
    r <- Response kit settings <$> newIORef False <*> newIORef ""
    -- Between the bindings and the calibration, at 96 dpi.
    made <-
        makeGroup kit report "The response" "trackkat_response" ButtonFace window (10, 500, 700, 238) (responseProc r)
    case made of
        Left e -> pure (Left e)
        Right w -> do
            aids <- makeAids kit report settings w
            -- Last, beneath what it frames.
            _ <- control kit w "BUTTON" "Response" bsGroupBox (0, 2, 700, 236) 0 BoldFont
            pure (w <$ aids)

-- | The response's window, on the window's thread.
data Response = Response
    { responseKit :: Kit
    , responseSettings :: Settings
    , quiet :: IORef Bool
      -- ^ whether the window, not the user, is changing a curve's controls
    , saidShown :: IORef String
      -- ^ the settings message shown
    }

responseProc :: Response -> WindowClosure
responseProc r w msg wp lp
    | msg == wM_CREATE = do
        build r w
        everyRefresh w
        pure 0
    | msg == wM_TIMER = do
        said <- shownSettingsMessage <$> snapshot
        before <- readIORef (saidShown r)
        when (said /= before) $ child w messageId >>= (`setText` said) >> writeIORef (saidShown r) said
        shown <- onScreen w
        when shown $ forM_ [minBound .. maxBound] $ \axis -> child w (partId axis Plot) >>= refreshPlot
        pure 0
    | msg == wM_COMMAND = do
        let ident = fromIntegral (wp .&. 0xFFFF)
            code = wp `div` 0x10000
        quietNow <- readIORef (quiet r)
        case whose ident of
            Just (axis, TextBox)
                | code == enChange && not quietNow -> do
                    noteChanged (responseSettings r) (axisSetting axis)
                    sync r w axis OnText
                | code == enKillFocus -> saveSoon (responseSettings r) 1
            Just (axis, MultiplierBox)
                | code == enChange && not quietNow -> do
                    noteChanged (responseSettings r) (axisSetting axis)
                    typed <- child w (partId axis MultiplierBox) >>= getText
                    forM_ (typedMultiplier typed) $ \f ->
                        precisionAt w axis >>= \p -> setMultiplier r w axis f p OnMultiplier
                | code == enKillFocus -> sync r w axis OnText >> saveSoon (responseSettings r) 1
            _
                | ident == curvesAsTextId -> do
                    on <- child w curvesAsTextId >>= \c -> send c bmGetCheck 0 0
                    showCurvesAsText w (fromIntegral on == bstChecked)
                | otherwise -> pure ()
        pure 0
    | msg == wmNotify = do
        let header = wordPtrToPtr (fromIntegral lp)
        code <- notifyCode header
        ident <- notifyFrom header >>= c_GetDlgCtrlID
        case whose (fromIntegral ident) of
            Just (axis, Arrows) | code == udnDeltaPos -> do
                delta <- upDownDelta header
                f <- toChange w axis
                p <- precisionAt w axis
                setMultiplier r w axis (stepMultiplier (if delta > 0 then StepUp else StepDown) f) p OnArrows
                saveSoon (responseSettings r) 500
                -- Stepped here, not by the arrows' own count.
                pure 1
            _ -> defWindowProc (Just w) msg wp lp
    | msg == wM_HSCROLL = do
        ident <- c_GetDlgCtrlID (wordPtrToPtr (fromIntegral lp))
        quietNow <- readIORef (quiet r)
        case whose (fromIntegral ident) of
            Just (axis, Slider) | not quietNow -> do
                f <- toChange w axis
                p <- precisionAt w axis
                setMultiplier r w axis f p OnPrecision
                saveSoon (responseSettings r) 500
            _ -> pure ()
        pure 0
    | msg == wmCtlColorStatic = do
        ident <- c_GetDlgCtrlID (wordPtrToPtr (fromIntegral lp))
        if fromIntegral ident == messageId
            then pointerParam <$> labelColours (RGB 107 107 107) (wordPtrToPtr (fromIntegral wp))
            else defWindowProc (Just w) msg wp lp
    | otherwise = defWindowProc (Just w) msg wp lp

-- | The control of a curve the user is working.
data Working = OnText | OnMultiplier | OnArrows | OnPrecision
    deriving (Eq)

-- | Show an axis's curve, as its text has it, in its other controls and its
-- plot, but for the one the user is working.
sync :: Response -> HWND -> CurveAxis -> Working -> IO ()
sync r w axis working = do
    text <- part TextBox >>= getText
    let shown = curveShown axis text
    quietly r $ do
        when (working /= OnMultiplier) $ forM_ (multiplierShown shown) $ \m -> part MultiplierBox >>= (`setText` m)
        when (working /= OnPrecision) $
            part Slider >>= \s -> () <$ send s tbmSetPos 1 (fromIntegral (precisionShown shown))
        part Value >>= (`setText` show (precisionShown shown))
        part Note >>= (`setText` noteShown shown)
    part Plot >>= (`showInPlot` text)
    where
        part = child w . partId axis

-- | Replace an axis's curve with a multiplier and curve the user set.
setMultiplier :: Response -> HWND -> CurveAxis -> Double -> Int -> Working -> IO ()
setMultiplier r w axis f p working = do
    box <- child w (partId axis TextBox)
    quietly r (setText box (multiplierText f p))
    noteChanged (responseSettings r) (axisSetting axis)
    sync r w axis working

-- | The multiplier an axis's arrows or curve slider change.
toChange :: HWND -> CurveAxis -> IO Double
toChange w axis =
    multiplierToChange axis
        <$> (child w (partId axis MultiplierBox) >>= getText)
        <*> (child w (partId axis TextBox) >>= getText)

-- | The curve an axis's slider is at.
precisionAt :: HWND -> CurveAxis -> IO Int
precisionAt w axis = child w (partId axis Slider) >>= \s -> fromIntegral <$> send s tbmGetPos 0 0

quietly :: Response -> IO a -> IO a
quietly r act = do
    was <- readIORef (quiet r)
    bracket_ (writeIORef (quiet r) True) (writeIORef (quiet r) was) act

-- | Show each curve as its text, or as its multiplier and curve.
showCurvesAsText :: HWND -> Bool -> IO ()
showCurvesAsText w asText =
    forM_ [minBound .. maxBound] $ \axis -> do
        child w (partId axis TextBox) >>= (`showWindow` shown asText)
        forM_ [Times, MultiplierBox, Arrows, CurveWord, Slider, Value] $ \p ->
            child w (partId axis p) >>= (`showWindow` shown (not asText))
    where
        shown on = fromIntegral (if on then sW_SHOW else sW_HIDE)

messageId, curvesAsTextId :: Int
messageId = 701
curvesAsTextId = 702

-- | A control of an axis's curve.
data Part = Plot | Times | MultiplierBox | Arrows | CurveWord | Slider | Value | TextBox | Note
    deriving (Eq, Enum, Bounded)

partId :: CurveAxis -> Part -> Int
partId axis p = 710 + 10 * fromEnum axis + fromEnum p

-- | The axis and part of a control's ID, if it is one.
whose :: Int -> Maybe (CurveAxis, Part)
whose ident
    | ident >= 710 && axis <= fromEnum (maxBound :: CurveAxis) && p <= fromEnum (maxBound :: Part) =
        Just (toEnum axis, toEnum p)
    | otherwise = Nothing
    where
        (axis, p) = (ident - 710) `divMod` 10

-- | The settings message, Curves as text and each axis's curve, with their
-- help, showing their settings.
build :: Response -> HWND -> IO ()
build r w = do
    tips <- makeTips (responseKit r) w
    -- On the box's top edge, after its caption.
    caption <- measured (responseKit r) w $ \cv -> textWidth cv BoldFont "Response"
    let captionAt96 = (fromIntegral caption * 96 + kitDpi (responseKit r) `div` 2) `div` kitDpi (responseKit r)
    message <-
        control
            (responseKit r)
            w
            "STATIC"
            ""
            (sS_NOPREFIX .|. ssEndEllipsis)
            (8 + captionAt96 + 10, 4, 330, 16)
            messageId
            SmallFont
    tip tips message "Whether the last change was saved to trackkat.conf; changes apply at once"
    asText <-
        control
            (responseKit r)
            w
            "BUTTON"
            "Curves as text"
            (wS_TABSTOP .|. bS_AUTOCHECKBOX)
            (582, 0, 104, 20)
            curvesAsTextId
            UiFont
    tip tips asText "Edit the curves as text, as trackkat.conf has them, for any shape by points"
    forM_ [minBound .. maxBound] (makeCurve r w tips)

-- | An axis's plot, its name, its multiplier with arrows to step it, its
-- curve, its text, hidden until Curves as text, and what its multiplier
-- means.
makeCurve :: Response -> HWND -> Tips -> CurveAxis -> IO ()
makeCurve r w tips axis = do
    let i = fromEnum axis
        (x, y) = (12 + (i `mod` 3) * 226, 30 + (i `div` 3) * 72)
        right = x + 72
        make cls text style place p font = control (responseKit r) w cls text style place (partId axis p) font
        multiplierTip = "How many times further the view turns or moves than your head"
        precisionTip = "More curve -> Finer control near center of range"
    plot <- makePlot (responseKit r) w axis (x, y) (partId axis Plot)
    tip tips plot "Across, your head; up, the game's view. The dot is your head now"
    name <- control (responseKit r) w "STATIC" (axisName axis) 0 (right, y + 3, 40, 20) 0 BoldFont
    times <- label (responseKit r) w "\215" (right + 52, y, 12) (partId axis Times)
    box <- make "EDIT" "" (wS_TABSTOP .|. esAutoHScroll) (right + 66, y, 74, 23) MultiplierBox UiFont
    arrows <- make updownClass "" (udsAlignRight .|. udsArrowKeys .|. udsHotTrack) (0, 0, 0, 0) Arrows UiFont
    _ <- send arrows udmSetBuddy (pointerParam box) 0
    _ <- send arrows udmSetRange32 0 1000
    _ <- send arrows udmSetPos32 0 500
    mapM_ (\c -> tip tips c multiplierTip) [name, times, box, arrows]
    word <- make "STATIC" "Curve" 0 (right, y + 29, 52, 18) CurveWord SmallFont
    slider <- make trackbarClass "" (wS_TABSTOP .|. tbsNoTicks) (right + 48, y + 26, 72, 22) Slider UiFont
    _ <- send slider tbmSetRange 0 (100 * 0x10000)
    _ <- send slider tbmSetPageSize 0 10
    value <- make "STATIC" "0" 0 (right + 120, y + 29, 22, 18) Value SmallFont
    mapM_ (\c -> tip tips c precisionTip) [word, slider, value]
    text <- make "EDIT" "" (wS_TABSTOP .|. esAutoHScroll) (right, y + 25, 140, 23) TextBox UiFont
    showWindow text (fromIntegral sW_HIDE)
    tip tips text "A multiplier such as 1:6, or 1:6, curve 40, or points such as 10:10 45:120"
    note <- make "STATIC" "" (sS_NOPREFIX .|. ssEndEllipsis) (right, y + 49, 142, 16) Note SmallFont
    tip tips note "How far your head moves for the view to reach the end of its range"
    addField
        (responseSettings r)
        Field
            { fieldName = axisSetting axis
            , showValue = \v -> quietly r (setText text v) >> sync r w axis OnText
            , valueShown = getText text
            }
