-- | Each axis's response plot, with window = haskell: what
-- "TrackKat.UI.Curve" says it shows. "TrackKat.Gui.Response" makes them.
module TrackKat.Gui.Curve (registerCurve, makePlot, showInPlot, refreshPlot) where

import Control.Monad (void)
import Foreign.C.Types (CInt (..), CIntPtr (..))
import Foreign.Ptr (Ptr, nullPtr)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message (wM_ERASEBKGND, wM_PAINT)
import Graphics.Win32.Window (WindowClosure, defWindowProc, getClientRect)
import System.Win32.Types (BOOL, INT)

import TrackKat.Display (Tracked (..), shownHead, tracked)
import TrackKat.Gui.Calls (getText, setText)
import TrackKat.Gui.Controls (control)
import TrackKat.Gui.Kit (Kit, scaled)
import TrackKat.Gui.Paint
import TrackKat.Gui.Shown (snapshot)
import TrackKat.Gui.Win32 (dtCenter, gwlpUserData)
import TrackKat.Pose (HeadPose (..))
import TrackKat.UI.Curve
import TrackKat.UI.Palette
import TrackKat.UI.Response (CurveAxis (..), axisRange)

foreign import ccall unsafe "windows.h GetWindowLongPtrW" c_GetWindowLongPtr :: HWND -> INT -> IO CIntPtr
foreign import ccall unsafe "windows.h SetWindowLongPtrW" c_SetWindowLongPtr :: HWND -> INT -> CIntPtr -> IO CIntPtr
foreign import ccall unsafe "windows.h InvalidateRect" c_InvalidateRect :: HWND -> Ptr () -> BOOL -> IO BOOL

-- | Register the response plots' window class, reporting what fails in
-- them.
registerCurve :: Kit -> (String -> IO ()) -> IO (Either Int ())
registerCurve kit report = registerPart report "A response plot" "trackkat_curve" Unfilled (curveProc kit)

curveProc :: Kit -> WindowClosure
curveProc kit w msg wp lp
    | msg == wM_ERASEBKGND = pure 1
    | msg == wM_PAINT = do
        painted kit w $ \dc -> do
            (_, _, right, bottom) <- getClientRect w
            let (width, height) = (fromIntegral right, fromIntegral bottom)
            axis <- toEnum . fromIntegral <$> c_GetWindowLongPtr w gwlpUserData
            text <- getText w
            buffered dc (0, 0, width, height) (\mem -> paint mem axis text width height)
        pure 0
    | otherwise = defWindowProc (Just w) msg wp lp

-- | The axis's curve over a grid through the centre, and the head on it; or
-- a question mark, for text that isn't a curve.
paint :: Canvas -> CurveAxis -> String -> CInt -> CInt -> IO ()
paint dc axis text w h = do
    fillRect dc (0, 0, fromIntegral w, fromIntegral h) boxColour
    polyline dc Dotted 1 gridColour [(w `div` 2, 0), (w `div` 2, h)]
    polyline dc Dotted 1 gridColour [(0, h `div` 2), (w, h `div` 2)]
    shown <- snapshot
    let part = case axis of Yaw -> yaw; Pitch -> pitch; Roll -> roll; X -> tx; Y -> ty; Z -> tz
        x = part (shownHead shown)
    let s2 = scaled (canvasKit dc) 2
    case curvePlot (axisRange axis) text x (fromIntegral w, fromIntegral h) (fromIntegral s2) of
        Unreadable -> textAt dc SmallFont amber (0, 0, w, h) dtCenter "?"
        Plotted p -> do
            mapM_ (\(a, b) -> polyline dc Dotted 1 dim [pixel a, pixel b]) (plotPlain p)
            polyline dc Solid s2 accent (map pixel (plotCurve p))
            disc
                dc
                (case tracked shown of TrackedNow -> headTick; NotTrackedNow -> dim)
                1
                boxColour
                (pixel (plotHead p))
                (scaled (canvasKit dc) 3)
    where
        pixel (a, b) = (fromIntegral a, fromIntegral b)

-- | A plot of an axis's curve in a window, at x, y at 96 dpi, with an ID.
makePlot :: Kit -> HWND -> CurveAxis -> (Int, Int) -> Int -> IO HWND
makePlot kit parent axis (x, y) ident = do
    p <- control kit parent "trackkat_curve" "" 0 (x, y, 64, 64) ident UiFont
    -- See its use in curveProc.
    _ <- c_SetWindowLongPtr p gwlpUserData (fromIntegral (fromEnum axis))
    pure p

-- | Plot a curve's text. A plot keeps it as its window's text.
showInPlot :: HWND -> String -> IO ()
showInPlot p text = setText p text >> refreshPlot p

-- | Draw a plot again, as the head moves.
refreshPlot :: HWND -> IO ()
refreshPlot p = void (c_InvalidateRect p nullPtr False)
