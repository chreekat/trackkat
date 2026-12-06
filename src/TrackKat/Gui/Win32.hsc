-- | What the parts of trackkat's window drawn in Haskell take from
-- Windows' headers that the Win32 package doesn't give.
module TrackKat.Gui.Win32 (
    -- * Setting up
    withActCtx,
    withInitCommonControls,
    logPixelsY,
    LogFont,
    withNonClientMetrics,
    messageFontOf,
    spiGetNonClientMetrics,
    logFontSize,
    logFontHeight,
    setLogFontHeight,
    setLogFontBold,
    setLogFontFixed,
    setLogFontFace,

    -- * Window classes
    withWndClass,
    gwlpUserData,
    idcHand,

    -- * Messages
    wmPrintClient,
    wmCtlColorBtn,
    wmCtlColorStatic,
    wmContextMenu,
    wmMouseWheel,
    wmCtlColorEdit,
    wmXButtonDown,
    wmNcXButtonDown,
    wmAppCaptureMouse,
    msgWindow,
    msgMessage,
    msgWParam,
    dlgcWantAllKeys,
    dlgcWantTab,
    dlgcWantMessage,
    gwlpWndProc,
    gaRoot,
    setMinTrackSize,
    setMaxTrackSize,
    iconSmall,
    sizeMinimized,

    -- * Scrolling
    sbLineUp,
    sbLineDown,
    sbPageUp,
    sbPageDown,
    sbThumbTrack,
    sbThumbPosition,
    sbTop,
    sbBottom,
    swScrollChildren,
    swInvalidate,
    swErase,
    withScrollRange,

    -- * The screen
    spiGetWorkArea,
    gwlStyle,

    -- * Buttons and edit controls
    bmGetCheck,
    bmSetCheck,
    bstChecked,
    ssNotify,
    ssEtchedHorz,
    ssEtchedFrame,
    ssOwnerDraw,
    ssEndEllipsis,
    bsGroupBox,
    esAutoHScroll,
    enChange,
    enKillFocus,
    enSetFocus,
    bnClicked,
    bnDoubleClicked,
    esMultiline,
    esAutoVScroll,
    esWantReturn,

    -- * Trackbars
    trackbarClass,
    tbsNoTicks,
    tbmGetPos,
    tbmSetPos,
    tbmSetRange,
    tbmSetPageSize,
    emGetSel,
    emSetSel,
    emReplaceSel,
    emGetFirstVisibleLine,
    emLineFromChar,
    emLineIndex,
    emLineScroll,
    emScrollCaret,
    emSetLimitText,
    sbVert,
    withScrollInfo,

    -- * Up-down arrows
    updownClass,
    udsAlignRight,
    udsArrowKeys,
    udsHotTrack,
    udmSetBuddy,
    udmSetRange32,
    udmSetPos32,
    wmNotify,
    notifyFrom,
    notifyCode,
    udnDeltaPos,
    upDownDelta,

    -- * Tooltips
    ttsAlwaysTip,
    ttsNoPrefix,
    ttmSetMaxTipWidth,
    ttmSetDelayTime,
    ttdtAutoPop,
    ttmAddTool,
    ttmUpdateTipText,
    Tool (..),
    withToolInfo,

    -- * Text and icons
    hsBDiagonal,
    dtLeft,
    dtCenter,
    dtRight,
    dtSingleLine,
    dtVCenter,
    dtNoPrefix,
    dtCalcRect,
    dtEndEllipsis,
    dtWordBreak,
    dtEditControl,
    diNormal,

    -- * Drawn buttons
    drawItemWindow,
    drawItemDC,
    drawItemRect,
    drawItemState,
    odsSelected,
    odsFocus,
    odsNoFocusRect,
    bsOwnerDraw,
    bsTypeMask,

    -- * The tray icon
    withNotifyIconData,
    nimAdd,
    nimModify,
    nimDelete,
    nifIcon,
    nifTip,
    nifMessage,

    -- * The console
    ctrlCloseEvent,
    ctrlLogoffEvent,
    ctrlShutdownEvent,

    -- * Opening files
    seErrNoAssoc,
    coinitApartmentThreaded,
    coinitDisableOle1Dde,
    withOpenAsInfo,
    cancelledResult,
) where

#include <windows.h>
#include <shellapi.h>
#include <commctrl.h>
#include <shlobj.h>

import Data.Bits ((.|.))
import Foreign.C.String (withCWString, withCWStringLen)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (copyArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, plusPtr, wordPtrToPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import Data.Word (Word8)
import Graphics.Win32.GDI.Types (HBRUSH, HCURSOR, HDC, HICON, HWND)
import Graphics.Win32.Message (WindowMessage)
import Graphics.Win32.Window (WindowClosure)
import System.Win32.Types (DWORD, HINSTANCE, INT, LPCTSTR, LRESULT, UINT, WPARAM)

-- | An ACTCTXW for a manifest among a module's resources, by its path and
-- resource number.
withActCtx :: String -> Int -> (Ptr () -> IO a) -> IO a
withActCtx source resource act =
    withCWString source $ \s -> allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke ACTCTXW, cbSize} p (fromIntegral size :: UINT)
        #{poke ACTCTXW, dwFlags} p (#{const ACTCTX_FLAG_RESOURCE_NAME_VALID} :: DWORD)
        #{poke ACTCTXW, lpSource} p s
        #{poke ACTCTXW, lpResourceName} p (wordPtrToPtr (fromIntegral resource) :: LPCTSTR)
        act p
  where
    size = #{size ACTCTXW}

-- | An INITCOMMONCONTROLSEX for the classes the window uses: trackbars,
-- tooltips, up-down arrows and the standard controls.
withInitCommonControls :: (Ptr () -> IO a) -> IO a
withInitCommonControls act =
    allocaBytes size $ \p -> do
        #{poke INITCOMMONCONTROLSEX, dwSize} p (fromIntegral size :: DWORD)
        #{poke INITCOMMONCONTROLSEX, dwICC} p (#{const ICC_BAR_CLASSES} .|. #{const ICC_STANDARD_CLASSES} .|. #{const ICC_UPDOWN_CLASS} :: DWORD)
        act p
  where
    size = #{size INITCOMMONCONTROLSEX}

logPixelsY :: CInt
logPixelsY = #{const LOGPIXELSY}

-- | A LOGFONTW.
data LogFont

-- | A NONCLIENTMETRICSW, sized, and its size.
withNonClientMetrics :: (Ptr () -> UINT -> IO a) -> IO a
withNonClientMetrics act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke NONCLIENTMETRICSW, cbSize} p (fromIntegral size :: UINT)
        act p (fromIntegral size)
  where
    size = #{size NONCLIENTMETRICSW}

-- | A NONCLIENTMETRICSW's font for messages.
messageFontOf :: Ptr () -> Ptr LogFont
messageFontOf p = p `plusPtr` #{offset NONCLIENTMETRICSW, lfMessageFont}

spiGetNonClientMetrics :: UINT
spiGetNonClientMetrics = #{const SPI_GETNONCLIENTMETRICS}

logFontSize :: Int
logFontSize = #{size LOGFONTW}

-- | Its height: negative for the characters', positive for the cells'.
logFontHeight :: Ptr LogFont -> IO CInt
logFontHeight = #{peek LOGFONTW, lfHeight}

setLogFontHeight :: Ptr LogFont -> CInt -> IO ()
setLogFontHeight = #{poke LOGFONTW, lfHeight}

setLogFontBold :: Ptr LogFont -> IO ()
setLogFontBold p = #{poke LOGFONTW, lfWeight} p (#{const FW_BOLD} :: CInt)

setLogFontFixed :: Ptr LogFont -> IO ()
setLogFontFixed p = #{poke LOGFONTW, lfPitchAndFamily} p (#{const FIXED_PITCH} .|. #{const FF_MODERN} :: Word8)

-- | Its face's name, cut to fit lfFaceName.
setLogFontFace :: Ptr LogFont -> String -> IO ()
setLogFontFace p face =
    withCWStringLen face $ \(s, n) -> do
        let field = castPtr (p `plusPtr` #{offset LOGFONTW, lfFaceName})
            room = #{const LF_FACESIZE} - 1
        fillBytes field 0 (#{const LF_FACESIZE} * 2)
        copyArray field s (min n room)

-- | A WNDCLASSW of a procedure, instance, cursor, background brush, icon
-- (or null) and name, the rest zero.
withWndClass :: FunPtr WindowClosure -> HINSTANCE -> HCURSOR -> HBRUSH -> HICON -> LPCTSTR -> (Ptr () -> IO a) -> IO a
withWndClass proc inst cursor background icon name act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke WNDCLASSW, lpfnWndProc} p proc
        #{poke WNDCLASSW, hInstance} p inst
        #{poke WNDCLASSW, hCursor} p cursor
        #{poke WNDCLASSW, hbrBackground} p background
        #{poke WNDCLASSW, hIcon} p icon
        #{poke WNDCLASSW, lpszClassName} p name
        act p
  where
    size = #{size WNDCLASSW}

gwlpUserData :: INT
gwlpUserData = #{const GWLP_USERDATA}

idcHand :: LPCTSTR
idcHand = wordPtrToPtr #{const IDC_HAND}

wmPrintClient, wmCtlColorBtn, wmCtlColorStatic, wmContextMenu, wmMouseWheel :: WindowMessage
wmMouseWheel = #{const WM_MOUSEWHEEL}
wmPrintClient = #{const WM_PRINTCLIENT}
wmCtlColorBtn = #{const WM_CTLCOLORBTN}
wmCtlColorStatic = #{const WM_CTLCOLORSTATIC}
wmContextMenu = #{const WM_CONTEXTMENU}

wmCtlColorEdit, wmXButtonDown, wmNcXButtonDown :: WindowMessage
wmCtlColorEdit = #{const WM_CTLCOLOREDIT}
wmXButtonDown = #{const WM_XBUTTONDOWN}
wmNcXButtonDown = #{const WM_NCXBUTTONDOWN}

-- | Asks a binding list's Add button to take the mouse: see its use in
-- "TrackKat.Gui.Bindings".
wmAppCaptureMouse :: WindowMessage
wmAppCaptureMouse = #{const WM_APP} + 3

-- | The window a MSG is for.
msgWindow :: Ptr () -> IO HWND
msgWindow = #{peek MSG, hwnd}

msgMessage :: Ptr () -> IO WindowMessage
msgMessage = #{peek MSG, message}

msgWParam :: Ptr () -> IO WPARAM
msgWParam = #{peek MSG, wParam}

dlgcWantAllKeys, dlgcWantTab, dlgcWantMessage :: LRESULT
dlgcWantAllKeys = #{const DLGC_WANTALLKEYS}
dlgcWantTab = #{const DLGC_WANTTAB}
dlgcWantMessage = #{const DLGC_WANTMESSAGE}

gwlpWndProc :: INT
gwlpWndProc = #{const GWLP_WNDPROC}

gaRoot :: UINT
gaRoot = #{const GA_ROOT}

-- | Set a MINMAXINFO's smallest size the window can be dragged to.
setMinTrackSize :: Ptr () -> CInt -> CInt -> IO ()
setMinTrackSize p w h = do
    #{poke MINMAXINFO, ptMinTrackSize.x} p w
    #{poke MINMAXINFO, ptMinTrackSize.y} p h

-- | Set a MINMAXINFO's largest size the window can be dragged to.
setMaxTrackSize :: Ptr () -> CInt -> CInt -> IO ()
setMaxTrackSize p w h = do
    #{poke MINMAXINFO, ptMaxTrackSize.x} p w
    #{poke MINMAXINFO, ptMaxTrackSize.y} p h

sizeMinimized :: WPARAM
sizeMinimized = #{const SIZE_MINIMIZED}

iconSmall :: WPARAM
iconSmall = #{const ICON_SMALL}

sbLineUp, sbLineDown, sbPageUp, sbPageDown, sbThumbTrack, sbThumbPosition, sbTop, sbBottom :: WPARAM
sbLineUp = #{const SB_LINEUP}
sbLineDown = #{const SB_LINEDOWN}
sbPageUp = #{const SB_PAGEUP}
sbPageDown = #{const SB_PAGEDOWN}
sbThumbTrack = #{const SB_THUMBTRACK}
sbThumbPosition = #{const SB_THUMBPOSITION}
sbTop = #{const SB_TOP}
sbBottom = #{const SB_BOTTOM}

swScrollChildren, swInvalidate, swErase :: UINT
swScrollChildren = #{const SW_SCROLLCHILDREN}
swInvalidate = #{const SW_INVALIDATE}
swErase = #{const SW_ERASE}

-- | A SCROLLINFO setting a scroll bar's range, from 0 to a largest
-- position, and its page.
withScrollRange :: CInt -> UINT -> (Ptr () -> IO a) -> IO a
withScrollRange top page act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke SCROLLINFO, cbSize} p (fromIntegral size :: UINT)
        #{poke SCROLLINFO, fMask} p (#{const SIF_RANGE} .|. #{const SIF_PAGE} :: UINT)
        #{poke SCROLLINFO, nMax} p top
        #{poke SCROLLINFO, nPage} p page
        act p
  where
    size = #{size SCROLLINFO}

spiGetWorkArea :: UINT
spiGetWorkArea = #{const SPI_GETWORKAREA}

gwlStyle :: INT
gwlStyle = #{const GWL_STYLE}

bmGetCheck, bmSetCheck :: WindowMessage
bmGetCheck = #{const BM_GETCHECK}
bmSetCheck = #{const BM_SETCHECK}

bstChecked :: WPARAM
bstChecked = #{const BST_CHECKED}

ssNotify, ssEtchedHorz, ssEtchedFrame, ssEndEllipsis, ssOwnerDraw :: DWORD
ssOwnerDraw = #{const SS_OWNERDRAW}
ssEtchedFrame = #{const SS_ETCHEDFRAME}
ssEndEllipsis = #{const SS_ENDELLIPSIS}
ssNotify = #{const SS_NOTIFY}
ssEtchedHorz = #{const SS_ETCHEDHORZ}

bsGroupBox :: DWORD
bsGroupBox = #{const BS_GROUPBOX}

esAutoHScroll, esMultiline, esAutoVScroll, esWantReturn :: DWORD
esAutoHScroll = #{const ES_AUTOHSCROLL}
esMultiline = #{const ES_MULTILINE}
esAutoVScroll = #{const ES_AUTOVSCROLL}
esWantReturn = #{const ES_WANTRETURN}

-- | An edit control's notifications in WM_COMMAND: its text changed, and it
-- lost the keyboard.
enChange, enKillFocus, enSetFocus :: WPARAM
enChange = #{const EN_CHANGE}
enKillFocus = #{const EN_KILLFOCUS}
enSetFocus = #{const EN_SETFOCUS}

bnClicked, bnDoubleClicked :: WPARAM
bnClicked = #{const BN_CLICKED}
bnDoubleClicked = #{const BN_DOUBLECLICKED}

trackbarClass :: String
trackbarClass = "msctls_trackbar32"

tbsNoTicks :: DWORD
tbsNoTicks = #{const TBS_NOTICKS}

tbmGetPos, tbmSetPos, tbmSetRange, tbmSetPageSize :: WindowMessage
tbmGetPos = #{const TBM_GETPOS}
tbmSetPos = #{const TBM_SETPOS}
tbmSetRange = #{const TBM_SETRANGE}
tbmSetPageSize = #{const TBM_SETPAGESIZE}

emGetSel, emSetSel, emReplaceSel, emGetFirstVisibleLine, emLineFromChar, emLineIndex, emLineScroll, emScrollCaret, emSetLimitText :: WindowMessage
emGetSel = #{const EM_GETSEL}
emSetSel = #{const EM_SETSEL}
emReplaceSel = #{const EM_REPLACESEL}
emGetFirstVisibleLine = #{const EM_GETFIRSTVISIBLELINE}
emLineFromChar = #{const EM_LINEFROMCHAR}
emLineIndex = #{const EM_LINEINDEX}
emLineScroll = #{const EM_LINESCROLL}
emScrollCaret = #{const EM_SCROLLCARET}
emSetLimitText = #{const EM_SETLIMITTEXT}

sbVert :: CInt
sbVert = #{const SB_VERT}

-- | A SCROLLINFO asking for everything, to fill, and then its page,
-- position, largest position, and where its box is being dragged.
withScrollInfo :: (Ptr () -> IO a) -> IO (a, (UINT, CInt, CInt, CInt))
withScrollInfo act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke SCROLLINFO, cbSize} p (fromIntegral size :: UINT)
        #{poke SCROLLINFO, fMask} p (#{const SIF_ALL} :: UINT)
        r <- act p
        page <- #{peek SCROLLINFO, nPage} p
        pos <- #{peek SCROLLINFO, nPos} p
        top <- #{peek SCROLLINFO, nMax} p
        dragged <- #{peek SCROLLINFO, nTrackPos} p
        pure (r, (page, pos, top, dragged))
  where
    size = #{size SCROLLINFO}

ttsAlwaysTip, ttsNoPrefix :: DWORD
ttsAlwaysTip = #{const TTS_ALWAYSTIP}
ttsNoPrefix = #{const TTS_NOPREFIX}

ttmSetMaxTipWidth, ttmSetDelayTime, ttmAddTool, ttmUpdateTipText :: WindowMessage
ttmSetMaxTipWidth = #{const TTM_SETMAXTIPWIDTH}
ttmSetDelayTime = #{const TTM_SETDELAYTIME}
ttmAddTool = #{const TTM_ADDTOOLW}
ttmUpdateTipText = #{const TTM_UPDATETIPTEXTW}

ttdtAutoPop :: CInt
ttdtAutoPop = #{const TTDT_AUTOPOP}

-- | What a tooltip shows help on.
data Tool
    = -- | a control
      ToolControl HWND
    | -- | part of a window, by an ID of its own among the window's, at its
      -- left, top, right and bottom in pixels
      ToolArea HWND UINT (CInt, CInt, CInt, CInt)

-- | A TTTOOLINFOW for help on a tool, shown over a window, with a text:
-- the size every version of the common controls understands, and the
-- tooltip watching the mouse itself.
withToolInfo :: HWND -> Tool -> LPCTSTR -> (Ptr () -> IO a) -> IO a
withToolInfo owner tool text act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke TTTOOLINFOW, cbSize} p (#{const TTTOOLINFOW_V2_SIZE} :: UINT)
        case tool of
            ToolControl control -> do
                #{poke TTTOOLINFOW, uFlags} p (#{const TTF_IDISHWND} .|. #{const TTF_SUBCLASS} :: UINT)
                #{poke TTTOOLINFOW, hwnd} p owner
                #{poke TTTOOLINFOW, uId} p control
            ToolArea w ident (l, t, r, b) -> do
                #{poke TTTOOLINFOW, uFlags} p (#{const TTF_SUBCLASS} :: UINT)
                #{poke TTTOOLINFOW, hwnd} p w
                #{poke TTTOOLINFOW, uId} p (fromIntegral ident :: WPARAM)
                #{poke TTTOOLINFOW, rect.left} p l
                #{poke TTTOOLINFOW, rect.top} p t
                #{poke TTTOOLINFOW, rect.right} p r
                #{poke TTTOOLINFOW, rect.bottom} p b
        #{poke TTTOOLINFOW, lpszText} p text
        act p
  where
    size = #{size TTTOOLINFOW}

updownClass :: String
updownClass = "msctls_updown32"

udsAlignRight, udsArrowKeys, udsHotTrack :: DWORD
udsAlignRight = #{const UDS_ALIGNRIGHT}
udsArrowKeys = #{const UDS_ARROWKEYS}
udsHotTrack = #{const UDS_HOTTRACK}

udmSetBuddy, udmSetRange32, udmSetPos32 :: WindowMessage
udmSetBuddy = #{const UDM_SETBUDDY}
udmSetRange32 = #{const UDM_SETRANGE32}
udmSetPos32 = #{const UDM_SETPOS32}

wmNotify :: WindowMessage
wmNotify = #{const WM_NOTIFY}

-- | A notification's control, of an NMHDR.
notifyFrom :: Ptr () -> IO HWND
notifyFrom = #{peek NMHDR, hwndFrom}

notifyCode :: Ptr () -> IO UINT
notifyCode = #{peek NMHDR, code}

-- | Up-down arrows about to step.
udnDeltaPos :: UINT
udnDeltaPos = #{const UDN_DELTAPOS}

-- | How far an NMUPDOWN steps.
upDownDelta :: Ptr () -> IO CInt
upDownDelta = #{peek NMUPDOWN, iDelta}

-- | A hatch of lines up to the right.
hsBDiagonal :: INT
hsBDiagonal = #{const HS_BDIAGONAL}

dtLeft, dtCenter, dtRight, dtSingleLine, dtVCenter, dtNoPrefix, dtCalcRect, dtEndEllipsis, dtWordBreak, dtEditControl :: UINT
dtLeft = #{const DT_LEFT}
dtCenter = #{const DT_CENTER}
dtRight = #{const DT_RIGHT}
dtSingleLine = #{const DT_SINGLELINE}
dtVCenter = #{const DT_VCENTER}
dtNoPrefix = #{const DT_NOPREFIX}
dtCalcRect = #{const DT_CALCRECT}
dtEndEllipsis = #{const DT_END_ELLIPSIS}
dtWordBreak = #{const DT_WORDBREAK}
dtEditControl = #{const DT_EDITCONTROL}

diNormal :: UINT
diNormal = #{const DI_NORMAL}

-- | A DRAWITEMSTRUCT's control.
drawItemWindow :: Ptr () -> IO HWND
drawItemWindow = #{peek DRAWITEMSTRUCT, hwndItem}

drawItemDC :: Ptr () -> IO HDC
drawItemDC = #{peek DRAWITEMSTRUCT, hDC}

-- | A DRAWITEMSTRUCT's left, top, right and bottom.
drawItemRect :: Ptr () -> IO (CInt, CInt, CInt, CInt)
drawItemRect p =
    (,,,)
        <$> #{peek DRAWITEMSTRUCT, rcItem.left} p
        <*> #{peek DRAWITEMSTRUCT, rcItem.top} p
        <*> #{peek DRAWITEMSTRUCT, rcItem.right} p
        <*> #{peek DRAWITEMSTRUCT, rcItem.bottom} p

drawItemState :: Ptr () -> IO UINT
drawItemState = #{peek DRAWITEMSTRUCT, itemState}

odsSelected, odsFocus, odsNoFocusRect :: UINT
odsSelected = #{const ODS_SELECTED}
odsFocus = #{const ODS_FOCUS}
odsNoFocusRect = #{const ODS_NOFOCUSRECT}

-- | A button's style drawn by its parent, and the part of its style that says
-- which kind of button it is.
bsOwnerDraw, bsTypeMask :: DWORD
bsOwnerDraw = #{const BS_OWNERDRAW}
bsTypeMask = #{const BS_TYPEMASK}

-- | A NOTIFYICONDATAW of a window, icon ID, flags, callback message, icon
-- and tooltip, the rest zero; the tooltip cut to fit szTip.
withNotifyIconData :: HWND -> UINT -> UINT -> WindowMessage -> HICON -> String -> (Ptr () -> IO a) -> IO a
withNotifyIconData w uid flags callback icon tip act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke NOTIFYICONDATAW, cbSize} p (fromIntegral size :: DWORD)
        #{poke NOTIFYICONDATAW, hWnd} p w
        #{poke NOTIFYICONDATAW, uID} p uid
        #{poke NOTIFYICONDATAW, uFlags} p flags
        #{poke NOTIFYICONDATAW, uCallbackMessage} p callback
        #{poke NOTIFYICONDATAW, hIcon} p icon
        withCWStringLen tip $ \(s, n) ->
            copyArray (castPtr (p `plusPtr` #{offset NOTIFYICONDATAW, szTip})) s (min n (tipMax - 1))
        act p
  where
    size = #{size NOTIFYICONDATAW}

-- | NOTIFYICONDATAW's szTip, in characters with the NUL.
tipMax :: Int
tipMax = 128

nimAdd, nimModify, nimDelete :: DWORD
nimAdd = #{const NIM_ADD}
nimModify = #{const NIM_MODIFY}
nimDelete = #{const NIM_DELETE}

nifIcon, nifTip, nifMessage :: UINT
nifIcon = #{const NIF_ICON}
nifTip = #{const NIF_TIP}
nifMessage = #{const NIF_MESSAGE}

-- | ShellExecuteW's result when nothing is set to open a file of its kind.
seErrNoAssoc :: Int
seErrNoAssoc = #{const SE_ERR_NOASSOC}

coinitApartmentThreaded, coinitDisableOle1Dde :: DWORD
coinitApartmentThreaded = #{const COINIT_APARTMENTTHREADED}
coinitDisableOle1Dde = #{const COINIT_DISABLE_OLE1DDE}

-- | An OPENASINFO asking which program should open a file, as Explorer
-- does, letting the user make it the one for files of its kind, and
-- opening it with the program chosen.
withOpenAsInfo :: LPCTSTR -> (Ptr () -> IO a) -> IO a
withOpenAsInfo file act =
    allocaBytes size $ \p -> do
        fillBytes p 0 size
        #{poke OPENASINFO, pcszFile} p file
        #{poke OPENASINFO, oaifInFlags} p (#{const OAIF_ALLOW_REGISTRATION} .|. #{const OAIF_EXEC} :: CInt)
        act p
  where
    size = #{size OPENASINFO}

-- | The HRESULT of something the user cancelled.
cancelledResult :: CInt
cancelledResult = fromIntegral (0x800704C7 :: Integer)

ctrlCloseEvent, ctrlLogoffEvent, ctrlShutdownEvent :: DWORD
ctrlCloseEvent = #{const CTRL_CLOSE_EVENT}
ctrlLogoffEvent = #{const CTRL_LOGOFF_EVENT}
ctrlShutdownEvent = #{const CTRL_SHUTDOWN_EVENT}
