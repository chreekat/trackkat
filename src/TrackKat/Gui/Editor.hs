-- | Opening a file in an editor, with window = haskell.
module TrackKat.Gui.Editor (openInEditor) where

import Control.Monad (unless, void)
import Data.Bits ((.|.))
import Foreign.C.String (withCWString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr, nullPtr, ptrToIntPtr)
import Graphics.Win32.GDI.Types (HWND)
import Graphics.Win32.Window (sW_SHOWNORMAL)
import System.Win32.Types (DWORD, HANDLE, INT, LPCTSTR)

import TrackKat.Gui.Win32 (cancelledResult, coinitApartmentThreaded, coinitDisableOle1Dde, seErrNoAssoc, withOpenAsInfo)

-- Calls that may hand the thread's windows messages while they wait: safe.
foreign import ccall safe "shellapi.h ShellExecuteW"
    c_ShellExecute :: HWND -> LPCTSTR -> LPCTSTR -> LPCTSTR -> LPCTSTR -> INT -> IO HANDLE

foreign import ccall safe "shlobj.h SHOpenWithDialog" c_SHOpenWithDialog :: HWND -> Ptr () -> IO CInt
foreign import ccall unsafe "objbase.h CoInitializeEx" c_CoInitializeEx :: Ptr () -> DWORD -> IO CInt

-- | Open a file as Windows opens a file of its kind, over a window; with
-- nothing set to open it, ask which program should, as Explorer does, and
-- if the user cancels that, leave it; and failing those, in Notepad. On
-- the window's thread.
openInEditor :: HWND -> FilePath -> IO ()
openInEditor owner path = do
    -- Shell extensions may need COM.
    void (c_CoInitializeEx nullPtr (coinitApartmentThreaded .|. coinitDisableOle1Dde))
    opened <- withCWString "open" $ \verb -> withCWString path $ \file -> execute verb file nullPtr
    unless (opened > 32) $ do
        asked <-
            if opened == seErrNoAssoc
                then withCWString path $ \file -> withOpenAsInfo file (c_SHOpenWithDialog owner)
                else pure (-1)
        let answered = asked >= 0 || asked == cancelledResult
        unless answered $
            withCWString "notepad.exe" $ \notepad -> withCWString ("\"" ++ path ++ "\"") $ \quoted ->
                void (execute nullPtr notepad quoted)
    where
        execute verb file params =
            fromIntegral . ptrToIntPtr <$> c_ShellExecute owner verb file params nullPtr (fromIntegral sW_SHOWNORMAL)
                :: IO Int
