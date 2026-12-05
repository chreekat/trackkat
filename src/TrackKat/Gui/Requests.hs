-- | What passes from the parts of the window made in Haskell to the rest of
-- trackkat, and back, from any thread: what the user asks for, and the
-- binding lists' Add.
module TrackKat.Gui.Requests (
    Action (..),
    request,
    takeRequests,
    capture,
    capturing,
    queueBinding,
    takeBindings,
) where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)

import TrackKat.Config (KeyOrButton)
import TrackKat.Controls (Hotkey)

-- | Something the user asked for in the window or the tray.
data Action
    = RecenterAction
    | PauseAction
    | TrimAction
    | AimAction
    | CalibrateAction
    | -- | forget the learnt calibration and track afresh
      ClearCalibrationAction
    | QuitAction
    | -- | the strip's button, or its item in the tray's menu
      OfferAction
    | -- | look for a newer version now
      CheckForUpdatesAction
    | -- | a change in the window to save: take it with
      -- 'TrackKat.Gui.takeSavedSettings'
      SaveAction
    | -- | the Edit settings file button, which first asks to save a change
      -- waiting to be ('SaveAction'), but nothing else
      OpenSettingsAction
    | -- | a key pressed to add to a binding list, if it has a name
      KeyChosen Hotkey (Maybe KeyOrButton)
    deriving (Eq, Show)

-- | Ask for something.
request :: Action -> IO ()
request a = atomicModifyIORef' requests (\as -> (a : as, ()))

-- | What was asked for since the last call, in the order asked.
takeRequests :: IO [Action]
takeRequests = reverse <$> atomicModifyIORef' requests (\as -> ([], as))

-- | Set the binding list waiting for a key or joystick button to add, or
-- none.
capture :: Maybe Hotkey -> IO ()
capture k = atomicModifyIORef' waiting (const (k, ()))

-- | The binding list waiting for a key or joystick button to add, if any.
capturing :: IO (Maybe Hotkey)
capturing = readIORef waiting

-- | Add a binding to a hotkey's list in the window, and stop waiting for
-- one.
queueBinding :: Hotkey -> KeyOrButton -> IO ()
queueBinding k b = atomicModifyIORef' queued (\qs -> ((k, b) : qs, ()))

-- | The bindings to add since the last call, in the order queued.
takeBindings :: IO [(Hotkey, KeyOrButton)]
takeBindings = reverse <$> atomicModifyIORef' queued (\qs -> ([], qs))

-- | Newest first.
requests :: IORef [Action]
requests = unsafePerformIO (newIORef [])
{-# NOINLINE requests #-}

waiting :: IORef (Maybe Hotkey)
waiting = unsafePerformIO (newIORef Nothing)
{-# NOINLINE waiting #-}

-- | Newest first.
queued :: IORef [(Hotkey, KeyOrButton)]
queued = unsafePerformIO (newIORef [])
{-# NOINLINE queued #-}
