{-# LANGUAGE MultiWayIf #-}

-- | The control bindings in trackkat's window, with window = haskell: a
-- list of keys and buttons for each switch, in a column under it, which the
-- user edits as text ("TrackKat.UI.Bindings"), or adds to with its Add
-- button, which takes the next key, mouse button or joystick button
-- pressed.
module TrackKat.Gui.Bindings (makeBindings, clickAway) where

import Control.Exception (bracket_)
import Control.Monad (forM_, unless, void, when)
import Data.Bits (complement, shiftR, (.&.), (.|.))
import Data.Char (toUpper)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt (..), CIntPtr (..), CUInt (..))
import Foreign.Ptr (Ptr, nullPtr, wordPtrToPtr)
import Graphics.Win32.Control (bS_PUSHBUTTON)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Message
import Graphics.Win32.Window (WindowClosure, defWindowProc, wS_CHILD, wS_CLIPSIBLINGS, wS_TABSTOP, wS_VISIBLE)
import System.Win32.Info (cOLOR_BTNFACE)
import System.Win32.Types (BOOL, DWORD, HANDLE, LPARAM, UINT, WPARAM)

import TrackKat.Config (KeyOrButton, keyFromCodes, renderKeyOrButton)
import TrackKat.Controls (Hotkey (..))
import TrackKat.Gui.Calls (createWindow, getText, pointerParam, send, setFocus, setText)
import TrackKat.Gui.Controls (child, control)
import TrackKat.Gui.Kit (Kit, fontHandle, kitDpi, scaled)
import TrackKat.Gui.Paint
import TrackKat.Gui.Requests (Action (..), capture, capturing, request, takeBindings)
import TrackKat.Gui.Settings (Field (..), Settings, addField, noteChanged, saveSoon)
import TrackKat.Gui.Tips (makeTips, tip)
import TrackKat.Gui.Win32
import TrackKat.UI.Bindings (boxToList, listToBox, withBinding)
import TrackKat.UI.Draw (Align (..), Shape (..), scaledAt)

foreign import ccall unsafe "hts_modifiers_held" c_modifiers_held :: IO CUInt
foreign import ccall unsafe "windows.h GetDlgCtrlID" c_GetDlgCtrlID :: HWND -> IO CInt
foreign import ccall unsafe "windows.h GetFocus" c_GetFocus :: IO HWND
foreign import ccall unsafe "windows.h GetParent" c_GetParent :: HWND -> IO HWND
foreign import ccall unsafe "windows.h GetAncestor" c_GetAncestor :: HWND -> UINT -> IO HWND
foreign import ccall unsafe "windows.h GetCapture" c_GetCapture :: IO HWND
foreign import ccall unsafe "windows.h SetCapture" c_SetCapture :: HWND -> IO HWND
foreign import ccall safe "windows.h ReleaseCapture" c_ReleaseCapture :: IO BOOL
foreign import ccall unsafe "windows.h PostMessageW" c_PostMessage :: HWND -> WindowMessage -> WPARAM -> LPARAM -> IO BOOL
foreign import ccall unsafe "windows.h SetBkColor" c_SetBkColor :: Ptr () -> DWORD -> IO DWORD
foreign import ccall unsafe "windows.h GetSysColor" c_GetSysColor :: CInt -> IO DWORD
foreign import ccall unsafe "windows.h GetSysColorBrush" c_GetSysColorBrush :: CInt -> IO HANDLE

-- | The bindings, in a window, reporting what fails in them. Left is a
-- Windows error code.
makeBindings :: Kit -> (String -> IO ()) -> Settings -> HWND -> IO (Either Int HWND)
makeBindings kit report settings window = do
    b <- Bindings kit report settings <$> newIORef False <*> newIORef False
    -- Under the live view, at 96 dpi.
    makeGroup
        kit
        report
        "The control bindings"
        "trackkat_bindings"
        ButtonFace
        window
        (10, 354, 700, 146)
        (bindingsProc b)

data Bindings = Bindings
    { bindingsKit :: Kit
    , bindingsReport :: String -> IO ()
    , bindingsSettings :: Settings
    , quiet :: IORef Bool
      -- ^ whether a box's text is being set from the settings, not the user
    , swallowing :: IORef Bool
      -- ^ whether the key chosen is still to come up
    }

-- | The binding lists, in the order of their columns.
lists :: [Hotkey]
lists = [RecenterKey, PauseKey, TrimKey, AimKey]

column :: Hotkey -> Int
column k = length (takeWhile (/= k) lists)

setting :: Hotkey -> String
setting RecenterKey = "recenter"
setting PauseKey = "pause"
setting TrimKey = "trim"
setting AimKey = "aim"
setting MarkKey = "mark"

headingId, boxId, addId :: Hotkey -> Int
headingId k = 800 + column k
boxId k = 810 + column k
addId k = 820 + column k

-- | The list of a control's ID, if it is of a kind of control.
listOf :: (Hotkey -> Int) -> CInt -> Maybe Hotkey
listOf kind ident = case [k | k <- lists, kind k == fromIntegral ident] of
    k : _ -> Just k
    [] -> Nothing

bindingsTip :: String
bindingsTip = "Click text to manually edit. Tag with 'hold' or 'double' at end"

bindingsProc :: Bindings -> WindowClosure
bindingsProc b w msg wp lp
    | msg == wM_CREATE = build b w >> everyRefresh w >> pure 0
    | msg == wM_TIMER = takeBindings >>= mapM_ (add b w) >> pure 0
    | msg == wM_COMMAND = do
        let code = wp `shiftR` 16
        forM_ (listOf boxId ident) $ \k -> do
            -- White while edited; otherwise the list reads as plain text.
            when (code == enSetFocus || code == enKillFocus) (invalidate control')
            when (code == enChange) $ readIORef (quiet b) >>= (`unless` noteChanged (bindingsSettings b) (setting k))
            when (code == enKillFocus) $ do
                -- Back to the start of its lines.
                _ <- send control' emSetSel 0 0
                _ <- send control' emScrollCaret 0 0
                saveSoon (bindingsSettings b) 1
        forM_ (listOf addId ident) (startCapture w)
        pure 0
    | msg == wmCtlColorEdit = do
        focus <- c_GetFocus
        isBox <- (/= Nothing) . listOf boxId <$> c_GetDlgCtrlID control'
        if isBox && focus /= control'
            then do
                _ <- c_SetBkColor (wordPtrToPtr (fromIntegral wp)) =<< c_GetSysColor face
                pointerParam <$> c_GetSysColorBrush face
            else defWindowProc (Just w) msg wp lp
    | msg == wM_DRAWITEM = do
        let item = wordPtrToPtr (fromIntegral lp)
        drawItemWindow item >>= getText >>= drawHeading (bindingsKit b) item
        pure 1
    | otherwise = defWindowProc (Just w) msg wp lp
    where
        ident = fromIntegral (wp .&. 0xFFFF)
        control' = wordPtrToPtr (fromIntegral lp)
        face = fromIntegral cOLOR_BTNFACE

-- | Each list's heading, box and Add button, the box showing its setting,
-- with their help, and the box around them, its help the bindings' too.
build :: Bindings -> HWND -> IO ()
build b w = do
    tips <- makeTips kit w
    tip tips w bindingsTip
    forM_ lists $ \k -> do
        let x = 12 + column k * 173
        heading <-
            control
                kit
                w
                "STATIC"
                (map toUpper (setting k))
                (ssOwnerDraw .|. ssNotify)
                (x, 20, 155, 20)
                (headingId k)
                BoldFont
        box <-
            createWindow
                0
                "EDIT"
                ""
                ( wS_CHILD
                    .|. wS_VISIBLE
                    .|. wS_CLIPSIBLINGS
                    .|. wS_TABSTOP
                    .|. esMultiline
                    .|. esAutoVScroll
                    .|. esAutoHScroll
                    .|. esWantReturn
                )
                (s x, s 44, s 155, s 64)
                (Just w)
                (boxId k)
        _ <- send box wM_SETFONT (pointerParam (fontHandle kit SmallFont)) 0
        subclass (bindingsReport b) "A binding list" box listBox
        addButton <- control kit w "BUTTON" "Add\8230" (wS_TABSTOP .|. bS_PUSHBUTTON) (x, 112, 100, 24) (addId k) UiFont
        subclass (bindingsReport b) "An Add button" addButton (addProc b w k)
        forM_ [heading, box, addButton] (\c -> tip tips c bindingsTip)
        addField (bindingsSettings b) (listField b w k)
    -- Last, beneath the rest.
    void (control kit w "BUTTON" "Control bindings" bsGroupBox (0, 0, 700, 146) 0 BoldFont)
    where
        kit = bindingsKit b
        s = scaled kit . fromIntegral

-- | The setting a list's box shows, one binding to a line.
listField :: Bindings -> HWND -> Hotkey -> Field
listField b w k =
    Field
        { fieldName = setting k
        , showValue = \v -> box >>= \c -> quietly b (setText c (listToBox v))
        , valueShown = box >>= fmap boxToList . getText
        }
    where
        box = child w (boxId k)

quietly :: Bindings -> IO () -> IO ()
quietly b = bracket_ (writeIORef (quiet b) True) (writeIORef (quiet b) False)

-- | Add a binding to a list, unless it has it, and stop waiting for one to
-- add to it.
add :: Bindings -> HWND -> (Hotkey, KeyOrButton) -> IO ()
add b w (k, binding) = do
    box <- child w (boxId k)
    text <- getText box
    forM_ (withBinding (renderKeyOrButton binding) text) $ \list -> do
        quietly b (setText box (listToBox list))
        noteChanged (bindingsSettings b) (setting k)
        saveSoon (bindingsSettings b) 1
    waiting <- capturing
    when (waiting == Just k) (endCapture w)

-- | A list's heading, in spaced bold capitals over a thin rule.
drawHeading :: Kit -> Ptr () -> String -> IO ()
drawHeading kit item text = do
    dc <- Canvas kit <$> drawItemDC item
    (_, _, r, bottom) <- drawItemRect item
    let s = scaledAt (kitDpi kit)
        (right, b) = (fromIntegral r, fromIntegral bottom)
    fillFace dc (0, 0, fromIntegral r, fromIntegral bottom)
    draw dc (Text BoldFont (RGB 27 27 27) (s 1) AlignLeft (0, 0, right, b - s 3) text)
    draw dc (Fill (RGB 200 200 200) (0, b - 1, right, b))

-- | A list's box takes Enter for a new line, but leaves Tab, Esc and the
-- wheel to the window.
listBox :: WindowClosure -> WindowClosure
listBox classProc w msg wp lp
    | msg == wmMouseWheel = c_GetAncestor w gaRoot >>= \root -> send root msg wp lp
    | msg == wM_GETDLGCODE = do
        code <- classProc w msg wp lp
        enter <- if lp == 0 then pure False else isEnterDown (wordPtrToPtr (fromIntegral lp))
        pure ((code .&. complement (dlgcWantAllKeys .|. dlgcWantTab)) .|. (if enter then dlgcWantMessage else 0))
    | otherwise = classProc w msg wp lp

-- | Whether a MSG is Enter going down.
isEnterDown :: Ptr () -> IO Bool
isEnterDown m = do
    message <- msgMessage m
    key <- msgWParam m
    pure (message == wM_KEYDOWN && key == vkReturn)

-- Note [Adding a binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- An Add button, once clicked, waits for the next key, or middle or side
-- mouse button over trackkat's window, pressed (and trackkat for the next
-- joystick button, while 'capturing' says so) and asks for it to be added
-- to its list (KeyChosen). It takes the mouse once its click is done, so a
-- left or right click anywhere stops it waiting, as do the keyboard moving
-- on and another Add.

-- | Wait for a key or button to add to a list. See Note [Adding a binding].
startCapture :: HWND -> Hotkey -> IO ()
startCapture w k = do
    endCapture w
    capture (Just k)
    button <- child w (addId k)
    setText button "Press it now\8230"
    setFocus button
    void (c_PostMessage button wmAppCaptureMouse 0 0)

-- | Stop waiting for a key or button to add, if waiting.
endCapture :: HWND -> IO ()
endCapture w =
    capturing
        >>= mapM_
            ( \k -> do
                capture Nothing
                button <- child w (addId k)
                setText button "Add\8230"
                held <- c_GetCapture
                when (held == button) (void c_ReleaseCapture)
            )

-- | Ask for a key, or mouse button as a virtual-key code, with the
-- modifiers held, to be added to a list.
choose :: HWND -> Hotkey -> Int -> IO ()
choose w k vk = do
    mods <- c_modifiers_held
    request (KeyChosen k (keyFromCodes (fromIntegral mods) vk))
    endCapture w

-- | An Add button. See Note [Adding a binding].
addProc :: Bindings -> HWND -> Hotkey -> WindowClosure -> WindowClosure
addProc b w k classProc button msg wp lp = do
    waiting <- (== Just k) <$> capturing
    swallow <- readIORef (swallowing b)
    if
        | msg == wM_GETDLGCODE && waiting -> pure dlgcWantAllKeys
        | (msg == wM_KEYDOWN || msg == wM_SYSKEYDOWN) && waiting -> do
            unless (isModifier wp) $ writeIORef (swallowing b) True >> choose w k (fromIntegral wp)
            pure 0
        | msg == wmAppCaptureMouse -> when waiting (void (c_SetCapture button)) >> pure 0
        | msg == wM_MBUTTONDOWN && waiting -> choose w k vkMButton >> pure 0
        | msg == wmXButtonDown && waiting -> do
            choose w k (if wp `shiftR` 16 == 1 then vkXButton1 else vkXButton2)
            pure 1
        | (msg == wM_LBUTTONDOWN || msg == wM_RBUTTONDOWN) && waiting -> do
            held <- c_GetCapture
            if held == button then endCapture w >> pure 0 else classProc button msg wp lp
        | (msg == wM_CHAR || msg == wM_SYSCHAR) && (waiting || swallow) -> pure 0
        -- The key chosen coming up, and its modifiers, are the button's.
        | (msg == wM_KEYUP || msg == wM_SYSKEYUP) && (waiting || swallow) -> do
            unless (isModifier wp) (writeIORef (swallowing b) False)
            pure 0
        | msg == wM_KILLFOCUS && waiting -> endCapture w >> classProc button msg wp lp
        | otherwise -> classProc button msg wp lp

-- | Whether a virtual-key code is Shift, Ctrl, Alt or Windows.
isModifier :: WPARAM -> Bool
isModifier vk = vk `elem` [0x10, 0x11, 0x12, 0x5B, 0x5C, 0xA0, 0xA1, 0xA2, 0xA3, 0xA4, 0xA5]

vkMButton, vkXButton1, vkXButton2 :: Int
vkMButton = 0x04
vkXButton1 = 0x05
vkXButton2 = 0x06

vkReturn :: WPARAM
vkReturn = 0x0D

-- | A mouse button going down anywhere but in the list being edited ends
-- the edit, as the keyboard moving on does: much of the window takes no
-- keyboard, so a click there would otherwise leave it open. Given the
-- bindings' window and a message about to be dispatched.
clickAway :: HWND -> Ptr () -> IO ()
clickAway bindings m = do
    message <- msgMessage m
    when (message `elem` buttonsDown) $ do
        focus <- c_GetFocus
        target <- msgWindow m
        unless (focus == nullPtr || focus == target) $ do
            parent <- c_GetParent focus
            isBox <- (/= Nothing) . listOf boxId <$> c_GetDlgCtrlID focus
            when (parent == bindings && isBox) $ c_GetAncestor bindings gaRoot >>= setFocus
    where
        buttonsDown =
            [ wM_LBUTTONDOWN
            , wM_RBUTTONDOWN
            , wM_MBUTTONDOWN
            , wmXButtonDown
            , wM_NCLBUTTONDOWN
            , wM_NCRBUTTONDOWN
            , wM_NCMBUTTONDOWN
            , wmNcXButtonDown
            ]

invalidate :: HWND -> IO ()
invalidate c = void (c_InvalidateRect c nullPtr True)

foreign import ccall unsafe "windows.h InvalidateRect" c_InvalidateRect :: HWND -> Ptr () -> BOOL -> IO BOOL
