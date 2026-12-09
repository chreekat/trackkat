-- | trackkat's settings file, as @name = value@ lines: hotkey and joystick
-- button bindings, smoothing, response curves, aiming, the clip's shape and
-- which NPClient games load.
module TrackKat.Config
    ( Config (..)
    , NPClient (..)
    , Updates (..)
    , Startup (..)
    , HeadView (..)
    , parseHeadView
    , renderHeadView
    , WhichTracker (..)
    , WhichWindow (..)
    , defaultConfig
    , parseConfig
    , readSettings
    , renderConfig
    , describeChanges
    , retiredSettings
    , settingNames
    , settingValues
    , editSettings
    , parseCurve
    , ClipShape
    , clipShape
    , clipDistances
    , clipModel
    , wornDistances
    , Binding (..)
    , Gesture (..)
    , KeyOrButton (..)
    , Modifier (..)
    , Joystick (..)
    , maxButton
    , parseBinding
    , parseBindings
    , renderBinding
    , renderBindings
    , renderKeyOrButton
    , renderJoystick
    , modifierMask
    , virtualKey
    , keyFromCodes
    )
where

import Control.Exception (IOException, displayException, try)
import Data.Bits ((.&.), (.|.))
import Data.Char (digitToInt, isDigit, isSpace, toLower)
import Data.Foldable (traverse_)
import Data.List (dropWhileEnd, findIndices, intercalate, unsnoc)
import Data.Maybe (fromMaybe)

import TrackKat.Gesture (Gesture (..))
import TrackKat.Lights (Masking (..))
import TrackKat.Linear (norm, (^-^))
import TrackKat.Number
import TrackKat.Pose (Model (..), Tabs (..), triangle)
import TrackKat.Response
import TrackKat.TextFile (readText)

-- | trackkat's settings, as trackkat.conf holds them.
data Config = Config
    { recenterBindings :: [Binding]
    , pauseBindings :: [Binding]
    , trimBindings :: [Binding]
    , aimBindings :: [Binding]
    , markBindings :: [Binding]
    , response :: Response
    , clip :: ClipShape
    , npclient :: NPClient
    , updates :: Updates
    , startup :: Startup
    , lightMasking :: Masking
    , chosenTracker :: WhichTracker
    , chosenWindow :: WhichWindow
    , headView :: HeadView
    }
    deriving (Eq, Show)

-- | What the window's head view shows, as last clicked to: the head as
-- games see it, the head as the camera measures it with the clip on it, or
-- the camera's picture.
data HeadView = VirtualView | PhysicalView | CameraView
    deriving (Eq, Show)

-- | Which tracker tracks: the one as it was, or the one that scores every
-- hypothesis about a frame by one account (see Note [Two trackers] in
-- "TrackKat.Trackers").
data WhichTracker = OldTracker | NewTracker
    deriving (Eq, Show)

-- | Which window and tray icon trackkat shows: the one in C, or the one
-- being rebuilt in Haskell.
data WhichWindow = CWindow | HaskellWindow
    deriving (Eq, Show)

-- | Whether an installed trackkat looks for, and fetches, newer versions.
data Updates = UpdatesOn | UpdatesOff
    deriving (Eq, Show)

-- | Whether Windows starts trackkat, in the tray, when the user logs in.
data Startup = StartAtLogin | NoStartAtLogin
    deriving (Eq, Show)

-- | Whose NPClient DLL games load: trackkat's own, or that of NaturalPoint's
-- TrackIR software, which is signed, so anti-cheat such as BattlEye lets
-- games load it; trackkat then stands in for NaturalPoint's software.
data NPClient = TrackKatNPClient | TrackIRNPClient
    deriving (Eq, Show)

-- | The headset clip's triangle of reflectors, as distances in mm, left and
-- right being the wearer's: left to right, left to top, right to top. Only
-- 'clipShape' makes one, so its model always exists.
data ClipShape = ClipShape (Double, Double, Double) Model
    deriving (Show)

instance Eq ClipShape where
    a == b = clipDistances a == clipDistances b

-- | A clip from its three distances, if they are positive and form a
-- triangle. The top reflector's post is taken to lean back 45 degrees.
-- The reflectors are taken to be as on NaturalPoint's TrackClip: tape
-- covering 25 mm of tabs 10 mm in radius, the top one on the post where it
-- is bent 30 to 45 degrees, so by the middle of that (see Note [Curved
-- reflectors] in "TrackKat.Pose"). The camera faces the wearer, so the
-- model, which goes by the camera's left and right, has the wearer's sides
-- swapped.
clipShape :: Double -> Double -> Double -> Maybe ClipShape
clipShape lr lt rt
    | all (> 0) [lr, lt, rt] = ClipShape (lr, lt, rt) . onTabs <$> triangle 45 lr rt lt
    | otherwise = Nothing
    where
        onTabs m = m{mTabs = Tabs{tabRadius = 10, tapeArc = 25, postBend = 37.5}}

-- | The distances the shape was made from, as 'clipShape' takes them.
clipDistances :: ClipShape -> (Double, Double, Double)
clipDistances (ClipShape d _) = d

-- | A model's distances between reflectors as 'clipShape' takes them, its
-- sides swapped back to the wearer's.
wornDistances :: Model -> (Double, Double, Double)
wornDistances m = (norm (mRight m ^-^ mLeft m), norm (mTop m ^-^ mRight m), norm (mTop m ^-^ mLeft m))

-- | The clip of that shape, as tracking models it.
clipModel :: ClipShape -> Model
clipModel (ClipShape _ m) = m

-- | TrackIR's own keys, and none to trim, aim, or mark; linear curves with
-- gains tuned in DCS; strong smoothing; aiming that turns the view half as far
-- again as the head, smoothed more strongly still; the headset clip
-- trackkat was developed with, its post as it is now bent; trackkat's own
-- NPClient; still lights ignored; the old tracker; the window in C; the head
-- view as games see it.
defaultConfig :: Config
defaultConfig =
    Config
        { recenterBindings = [Binding (Key [] "F12") Tap]
        , pauseBindings = [Binding (Key [] "F9") Tap]
        , trimBindings = []
        , aimBindings = []
        , markBindings = []
        , response =
            Response
                { smoothing = knobSmoothing defaultKnobs
                , yawCurve = gain 6
                , pitchCurve = gain 7
                , rollCurve = gain 4
                , xCurve = gain 3
                , yCurve = gain 4
                , zCurve = gain 2.5
                , lean = LeanWithView
                , aim =
                    Aim
                        { aimSmoothing = knobSmoothing defaultAimKnobs
                        , aimYaw = gain 1.5
                        , aimPitch = gain 1.5
                        , aimRoll = gain 1.5
                        }
                }
        , clip = defaultClip
        , npclient = TrackKatNPClient
        , updates = UpdatesOn
        , startup = NoStartAtLogin
        , lightMasking = MaskLights
        , chosenTracker = OldTracker
        , chosenWindow = CWindow
        , headView = VirtualView
        }
    where
        gain g = Points [(1, g)]
        defaultClip = case clipShape 70 110 110 of
            Just c -> c
            Nothing -> error "defaultClip"

-- | A key or button, and the way of pressing it that does what it is
-- bound to.
data Binding = Binding
    { boundKey :: KeyOrButton
    , boundGesture :: Gesture
    }
    deriving (Eq, Show)

-- | A key, or a mouse button named as one, with modifiers held, each once
-- and in the order of 'Modifier'; or a joystick button numbered from 1.
data KeyOrButton = Key [Modifier] String | JoystickButton Joystick Int
    deriving (Eq, Show)

-- | In the order bindings are written with them.
data Modifier = Ctrl | Alt | Shift | Win
    deriving (Eq, Show, Enum, Bounded)

-- | The modifiers among the given ones, each once, in the order of
-- 'Modifier'.
heldInOrder :: [Modifier] -> [Modifier]
heldInOrder mods = [m | m <- [minBound ..], m `elem` mods]

renderModifier :: Modifier -> String
renderModifier Ctrl = "Ctrl"
renderModifier Alt = "Alt"
renderModifier Shift = "Shift"
renderModifier Win = "Win"

-- | A game controller: its product name, as Windows reports it, and which
-- of the attached controllers with that name it is, from 1.
data Joystick = Joystick String Int
    deriving (Eq, Show)

-- | The highest joystick button number trackkat watches, as
-- MAX_BUTTONS in cbits/joystick.c.
maxButton :: Int
maxButton = 256

-- | The smoothing settings as written: on or off, then steadiness and
-- responsiveness, each 0 to 100.
data Knobs = Knobs Bool Double Double

-- | A cutoff of about 1 Hz and a beta of about 0.05.
defaultKnobs :: Knobs
defaultKnobs = Knobs True 90 45

-- | Steadier than 'defaultKnobs', for laying the view on something small.
defaultAimKnobs :: Knobs
defaultAimKnobs = Knobs True 95 45

-- | The smoothing settings as written, for the view and for aiming.
data Dials = Dials Knobs Knobs

defaultDials :: Dials
defaultDials = Dials defaultKnobs defaultAimKnobs

knobSmoothing :: Knobs -> Smoothing
knobSmoothing (Knobs on s r) = if on then tuned s r else NoSmoothing

-- | The knobs that give a smoothing; off keeps the knobs given.
smoothingKnobs :: Knobs -> Smoothing -> Knobs
smoothingKnobs (Knobs _ s r) sm = maybe (Knobs False s r) (uncurry (Knobs True)) (tuning sm)

-- | Read a settings file. Unmentioned settings keep their defaults; the
-- error names the offending line. The smoothing settings combine, so their
-- order doesn't matter.
parseConfig :: String -> Either String Config
parseConfig str = do
    (c, Dials k a) <- foldl line (Right (defaultConfig, defaultDials)) (zip [1 :: Int ..] (lines str))
    let r = response c
    pure c{response = r{smoothing = knobSmoothing k, aim = (aim r){aimSmoothing = knobSmoothing a}}}
    where
        line acc (n, l) =
            acc >>= \cd -> case break (== '=') (takeWhile (/= '#') l) of
                (name, '=' : _) | trim name `elem` retired -> Right cd
                (name, '=' : value) -> either (Left . (where_ n ++)) Right (setting cd (trim name) (trim value))
                (blank, _)
                    | all isSpace blank -> Right cd
                    | otherwise -> Left (where_ n ++ "expected name = value")
        where_ n = "line " ++ show n ++ ": "

-- | Apply one setting, by name and value as written.
setting :: (Config, Dials) -> String -> String -> Either String (Config, Dials)
setting (c, d@(Dials k a)) name value =
    let resp = response c
        curve range f = (\cv -> (c{response = f cv resp}, d)) <$> parseCurve range value
        aimCurve range f = curve range (\cv x -> x{aim = f cv (aim x)})
        bindings f = (\b -> (f b, d)) <$> parseBindings value
     in case name of
            "recenter" -> bindings (\b -> c{recenterBindings = b})
            "pause" -> bindings (\b -> c{pauseBindings = b})
            "trim" -> bindings (\b -> c{trimBindings = b})
            "aim" -> bindings (\b -> c{aimBindings = b})
            "mark" -> bindings (\b -> c{markBindings = b})
            "smoothing" -> (\k' -> (c, Dials k' a)) <$> knob k
            "steadiness" -> (\k' -> (c, Dials k' a)) <$> knob k
            "responsiveness" -> (\k' -> (c, Dials k' a)) <$> knob k
            "yaw" -> curve yawRange (\cv x -> x{yawCurve = cv})
            "pitch" -> curve pitchRange (\cv x -> x{pitchCurve = cv})
            "roll" -> curve rollRange (\cv x -> x{rollCurve = cv})
            "x" -> curve leanRange (\cv x -> x{xCurve = cv})
            "y" -> curve leanRange (\cv x -> x{yCurve = cv})
            "z" -> curve leanRange (\cv x -> x{zCurve = cv})
            "lean" -> (\l -> (c{response = resp{lean = l}}, d)) <$> parseLean value
            "aim yaw" -> aimCurve yawRange (\cv x -> x{aimYaw = cv})
            "aim pitch" -> aimCurve pitchRange (\cv x -> x{aimPitch = cv})
            "aim roll" -> aimCurve rollRange (\cv x -> x{aimRoll = cv})
            "aim smoothing" -> (\a' -> (c, Dials k a')) <$> knob a
            "aim steadiness" -> (\a' -> (c, Dials k a')) <$> knob a
            "aim responsiveness" -> (\a' -> (c, Dials k a')) <$> knob a
            "clip" -> (\cl -> (c{clip = cl}, d)) <$> parseClip value
            "npclient" -> (\n -> (c{npclient = n}, d)) <$> parseNPClient value
            "updates" -> (\u -> (c{updates = u}, d)) <$> parseUpdates value
            "startup" -> (\st -> (c{startup = st}, d)) <$> parseStartup value
            "ignore lights" -> (\l -> (c{lightMasking = l}, d)) <$> parseMasking value
            "tracker" -> (\w -> (c{chosenTracker = w}, d)) <$> parseWhich value
            "window" -> (\w -> (c{chosenWindow = w}, d)) <$> parseWindow value
            "head view" -> (\v -> (c{headView = v}, d)) <$> parseHeadView value
            _ -> Left ("unknown setting " ++ show name)
    where
        -- One of a smoothing's three settings, the view's or aiming's, by the
        -- last word of its name.
        knob (Knobs on s r) = case last (words name) of
            "smoothing" -> case value of
                "on" -> Right (Knobs True s r)
                "off" -> Right (Knobs False s r)
                _ -> Left (name ++ " is on or off")
            "steadiness" -> (\v -> Knobs on v r) <$> parseKnob name value
            _ -> (\v -> Knobs on s v) <$> parseKnob name value

-- | Read and parse a settings file, whole so editors can replace it, giving
-- its text too.
readSettings :: FilePath -> IO (Either String (String, Config))
readSettings path =
    try (readText path) >>= \r -> pure $ case r of
        Left e -> Left (displayException (e :: IOException))
        Right text -> (\c -> (text, c)) <$> parseConfig text

-- | The settings file for these settings, each setting under a comment
-- that explains it.
renderConfig :: Config -> String
renderConfig c =
    unlines
        [ "# trackkat settings, kept in %APPDATA%\\trackkat with what trackkat"
        , "# learns, in trackkat.calibration."
        , "#"
        , "# Settings take effect as soon as the file is saved."
        , "#"
        , "# Keys and buttons, separated by commas, or none. For example:"
        , "#   recenter = F12, Throttle - HOTAS Warthog button 23"
        , "#   pause = Ctrl+F9, Mouse4"
        , "#   trim = NumPad5"
        , "#"
        , "# The easiest way to figure out joystick button names is by using"
        , "# trackkat's window. For a gaming mouse's extra buttons, give them F13"
        , "# to F24 in the mouse's own software and bind those."
        , "#"
        , "# One key or button can do several things. After it, write hold for"
        , "# what it does when held down for a moment, or double for what it"
        , "# does when pressed twice quickly. For example:"
        , "#   recenter = F12, Throttle - HOTAS Warthog button 4 double"
        , "#   trim = Throttle - HOTAS Warthog button 4"
        , "#   aim = Throttle - HOTAS Warthog button 4 hold"
        , "# A key with a hold or a double acts on a plain press only once it"
        , "# is clear that is all it was; other keys act as they go down."
        , "#"
        , "# aim: while aiming, the view turns from where it is with reduced"
        , "# sensitivity, for finer control: to lay a gunsight on something by"
        , "# head. A key or button with hold aims while it is held down; one"
        , "# without turns aiming on, then off. Recentering ends it."
        , "#"
        , "# mark: while trackkat records what the camera sees, as it does"
        , "# when started with --record, notes the moment in the recording:"
        , "# press it when tracking goes wrong."
        , settingText "recenter" (renderBindings (recenterBindings c))
        , settingText "pause" (renderBindings (pauseBindings c))
        , settingText "trim" (renderBindings (trimBindings c))
        , settingText "aim" (renderBindings (aimBindings c))
        , settingText "mark" (renderBindings (markBindings c))
        , ""
        , "# Smoothing calms the view while your head is still, at the cost of"
        , "# some lag when you move. Both settings run from 0 to 100."
        , "#"
        , "# steadiness: how still the view stays while your head is still. If"
        , "# the view jitters, raise it; if it feels floaty or drifts into place,"
        , "# lower it."
        , "#"
        , "# responsiveness: how closely the view keeps up when you move. If it"
        , "# lags behind your head, raise it; if it jitters as you move slowly,"
        , "# lower it."
        , "#"
        , "# smoothing = off turns smoothing off altogether."
        , "smoothing = " ++ (if on then "on" else "off")
        , "steadiness = " ++ renderNumber s
        , "responsiveness = " ++ renderNumber rs
        , ""
        , "# Response curves: how far the view turns or moves as your head does,"
        , "# the same both sides of center. Most simply a multiplier, as 1:6: the"
        , "# view turns 6 degrees for each degree your head turns, so turning"
        , "# 30 degrees looks straight behind you."
        , "#"
        , "# Draw any shape by defining more input:output points: degrees for yaw,"
        , "# pitch, and roll, mm for x, y, and z. Straight lines join the points,"
        , "# starting from 0:0, and carry on past the last one. For example, a"
        , "# deadzone then 1:1 is 0.5:0 1.5:1."
        , "#"
        , "# After a multiplier, a curve from 0 to 100: more curve gives finer"
        , "# control near the center of the range and makes large movements"
        , "# steeper, while the same head movement still reaches the end of the"
        , "# view. It's best to get a feel for this by playing with it in"
        , "# trackkat's window. For example:"
        , "#   yaw = 1:6, curve 40"
        , "yaw = " ++ renderCurve (yawCurve r)
        , "pitch = " ++ renderCurve (pitchCurve r)
        , "roll = " ++ renderCurve (rollCurve r)
        , "x = " ++ renderCurve (xCurve r)
        , "y = " ++ renderCurve (yCurve r)
        , "z = " ++ renderCurve (zCurve r)
        , ""
        , "# lean = view: leaning moves you relative to where you look in the"
        , "# game, so with the view turned to look behind you, leaning left looks"
        , "# out of the right side. Only turning left and right counts, not"
        , "# looking up or down. lean = screen: leaning moves you the same way"
        , "# whichever way you look."
        , "lean = " ++ renderLean (lean r)
        , ""
        , "# Aiming's own response. Its curves take how far your head has"
        , "# turned since you began aiming to how far the view turns from"
        , "# where it was, in degrees: at 1:1.5, half as far again as your"
        , "# head. Leaning is not changed by aiming. Its smoothing, of your"
        , "# head's turning, has the same three settings as above."
        , "aim yaw = " ++ renderCurve (aimYaw (aim r))
        , "aim pitch = " ++ renderCurve (aimPitch (aim r))
        , "aim roll = " ++ renderCurve (aimRoll (aim r))
        , "aim smoothing = " ++ (if aimOn then "on" else "off")
        , "aim steadiness = " ++ renderNumber aimS
        , "aim responsiveness = " ++ renderNumber aimRs
        , ""
        , "# clip: the headset clip's triangle of reflectors, in mm, measured"
        , "# center to center, with left and right as you wear it: your left to"
        , "# your right along the headband, your left to the top, then your"
        , "# right to the top. If the clip's post gets bent, measure it again"
        , "# and change this, or the view will be off."
        , "clip = " ++ renderClip (clip c)
        , ""
        , "# npclient = trackir: games load the NPClient of NaturalPoint's TrackIR"
        , "# software, which anti-cheat allows; start trackkat before the game."
        , "npclient = " ++ renderNPClient (npclient c)
        , ""
        , "# updates = on: once installed, trackkat looks for a newer version when"
        , "# it starts and every few hours, fetches it in the background, and"
        , "# switches to it when you click Restart to update, or when it next"
        , "# starts."
        , "updates = " ++ renderUpdates (updates c)
        , ""
        , "# startup = on: Windows starts trackkat in the tray when you log in, so"
        , "# it is running before any game, as anti-cheat mode needs."
        , "startup = " ++ renderStartup (startup c)
        , ""
        , "# ignore lights = on: bright lights that stay put, such as a lamp or a"
        , "# fire behind you, are learned in a few seconds and ignored, so that"
        , "# they don't stop trackkat finding the clip."
        , "ignore lights = " ++ renderMasking (lightMasking c)
        , ""
        , "# tracker = new: try the reworked tracking, which is still being"
        , "# proven. tracker = old: track as trackkat did before it."
        , "tracker = " ++ renderWhich (chosenTracker c)
        , ""
        , "# window = haskell: try the window being rebuilt in Haskell, not yet"
        , "# whole, from when trackkat next starts. window = c: the window in C."
        , "window = " ++ renderWindow (chosenWindow c)
        , ""
        , "# head view: what the window shows of your head: virtual, physical, or camera."
        , "head view = " ++ renderHeadView (headView c)
        ]
    where
        r = response c
        Knobs on s rs = smoothingKnobs defaultKnobs (smoothing r)
        Knobs aimOn aimS aimRs = smoothingKnobs defaultAimKnobs (aimSmoothing (aim r))

-- | A line for the console saying which settings differ in the new config,
-- leaving out the head view, which the window saves as it is clicked through.
describeChanges :: Config -> Config -> String
describeChanges old new = case [n ++ " = " ++ v | (n, v) <- settings new, lookup n (settings old) /= Just v] of
    [] -> "Settings reloaded."
    changes -> "Settings reloaded: " ++ intercalate ", " changes
    where
        settings c =
            let r = response c
             in [ ("recenter", renderBindings (recenterBindings c))
                , ("pause", renderBindings (pauseBindings c))
                , ("trim", renderBindings (trimBindings c))
                , ("aim", renderBindings (aimBindings c))
                , ("mark", renderBindings (markBindings c))
                ]
                    ++ knobs "" (smoothingKnobs defaultKnobs (smoothing r))
                    ++ [ (name, renderCurve (f r))
                       | (name, f) <-
                            [ ("yaw", yawCurve)
                            , ("pitch", pitchCurve)
                            , ("roll", rollCurve)
                            , ("x", xCurve)
                            , ("y", yCurve)
                            , ("z", zCurve)
                            ]
                       ]
                    ++ [("lean", renderLean (lean r))]
                    ++ [ (name, renderCurve (f (aim r)))
                       | (name, f) <- [("aim yaw", aimYaw), ("aim pitch", aimPitch), ("aim roll", aimRoll)]
                       ]
                    ++ knobs "aim " (smoothingKnobs defaultAimKnobs (aimSmoothing (aim r)))
                    ++ [ ("clip", renderClip (clip c))
                       , ("npclient", renderNPClient (npclient c))
                       , ("updates", renderUpdates (updates c))
                       , ("startup", renderStartup (startup c))
                       , ("ignore lights", renderMasking (lightMasking c))
                       , ("tracker", renderWhich (chosenTracker c))
                       , ("window", renderWindow (chosenWindow c))
                       ]
        -- A smoothing's settings, by what its names begin with; turned off, its
        -- knobs do nothing, so they are no change.
        knobs which (Knobs False _ _) = [(which ++ "smoothing", "off")]
        knobs which (Knobs True s rs) =
            [ (which ++ "smoothing", "on")
            , (which ++ "steadiness", renderNumber s)
            , (which ++ "responsiveness", renderNumber rs)
            ]

parseLean :: String -> Either String Lean
parseLean "view" = Right LeanWithView
parseLean "screen" = Right LeanWithScreen
parseLean _ = Left "lean is view or screen"

renderLean :: Lean -> String
renderLean LeanWithView = "view"
renderLean LeanWithScreen = "screen"

parseNPClient :: String -> Either String NPClient
parseNPClient "trackkat" = Right TrackKatNPClient
parseNPClient "trackir" = Right TrackIRNPClient
parseNPClient _ = Left "npclient is trackkat or trackir"

renderNPClient :: NPClient -> String
renderNPClient TrackKatNPClient = "trackkat"
renderNPClient TrackIRNPClient = "trackir"

parseUpdates :: String -> Either String Updates
parseUpdates "on" = Right UpdatesOn
parseUpdates "off" = Right UpdatesOff
parseUpdates _ = Left "updates is on or off"

renderUpdates :: Updates -> String
renderUpdates UpdatesOn = "on"
renderUpdates UpdatesOff = "off"

parseStartup :: String -> Either String Startup
parseStartup "on" = Right StartAtLogin
parseStartup "off" = Right NoStartAtLogin
parseStartup _ = Left "startup is on or off"

renderStartup :: Startup -> String
renderStartup StartAtLogin = "on"
renderStartup NoStartAtLogin = "off"

parseMasking :: String -> Either String Masking
parseMasking "on" = Right MaskLights
parseMasking "off" = Right NoMasking
parseMasking _ = Left "ignore lights is on or off"

renderMasking :: Masking -> String
renderMasking MaskLights = "on"
renderMasking NoMasking = "off"

parseWhich :: String -> Either String WhichTracker
parseWhich "old" = Right OldTracker
parseWhich "new" = Right NewTracker
parseWhich _ = Left "tracker is old or new"

renderWhich :: WhichTracker -> String
renderWhich OldTracker = "old"
renderWhich NewTracker = "new"

parseWindow :: String -> Either String WhichWindow
parseWindow "c" = Right CWindow
parseWindow "haskell" = Right HaskellWindow
parseWindow _ = Left "window is c or haskell"

renderWindow :: WhichWindow -> String
renderWindow CWindow = "c"
renderWindow HaskellWindow = "haskell"

parseHeadView :: String -> Either String HeadView
parseHeadView "virtual" = Right VirtualView
parseHeadView "physical" = Right PhysicalView
parseHeadView "camera" = Right CameraView
parseHeadView _ = Left "head view is virtual, physical, or camera"

renderHeadView :: HeadView -> String
renderHeadView VirtualView = "virtual"
renderHeadView PhysicalView = "physical"
renderHeadView CameraView = "camera"

-- | Read three distances in mm, separated by spaces or commas or both.
parseClip :: String -> Either String ClipShape
parseClip value = case traverse parseNumber (words (map (\ch -> if ch == ',' then ' ' else ch) value)) of
    Just [lr, lt, rt] -> maybe (Left "the clip's three distances don't make a triangle") Right (clipShape lr lt rt)
    _ ->
        Left
            "clip is three distances in mm, as you wear it: left to right, left to top, and right to top, like 70 110 110"

renderClip :: ClipShape -> String
renderClip cl = let (lr, lt, rt) = clipDistances cl in unwords (map renderNumber [lr, lt, rt])

-- | Notes on the lines of a settings file that set something trackkat no
-- longer has, which 'parseConfig' ignores.
retiredSettings :: String -> [String]
retiredSettings str =
    [ "line " ++ show n ++ ": " ++ name ++ " is no longer a setting; ignoring it."
    | (n, Just (name, _)) <- zip [1 :: Int ..] (map settingLine (lines str))
    , name `elem` retired
    ]

-- | Settings trackkat no longer has, which older settings files still set.
retired :: [String]
retired = ["drift"]

-- | The names of the settings, in the order the default file lists them.
settingNames :: [String]
settingNames = map fst (settingLines (renderConfig defaultConfig))

-- | Each setting's value as a settings file writes it, or as the default
-- file does where this one doesn't set it.
settingValues :: String -> [(String, String)]
settingValues str = [(n, fromMaybe d (lookup n written)) | (n, d) <- settingLines (renderConfig defaultConfig)]
    where
        -- The last line setting a name is the one that counts.
        written = reverse (settingLines str)

-- | The settings a file's lines set, in order, as written.
settingLines :: String -> [(String, String)]
settingLines str = [(n, v) | Just (n, v) <- map settingLine (lines str)]

-- | A line setting a name to a value; nothing follows the = when the value
-- is empty.
settingText :: String -> String -> String
settingText n v = n ++ " =" ++ (if null v then "" else " " ++ v)

settingLine :: String -> Maybe (String, String)
settingLine l = case break (== '=') (takeWhile (/= '#') l) of
    (name, '=' : value) -> Just (trim name, trim value)
    _ -> Nothing

-- | Give settings new values in a settings file, keeping the rest of the
-- file, comments included. A changed setting's value is replaced on the line
-- that sets it (the last, if several do), keeping that line's comment, or a
-- line is added for it at the end. Left names a setting that isn't valid, or
-- the line of the result that isn't.
editSettings :: [(String, String)] -> String -> Either String String
editSettings new str
    | null changed = Right str
    | otherwise = do
        traverse_
            (\(n, v) -> either (Left . ((n ++ ": ") ++)) Right (setting (defaultConfig, defaultDials) n v))
            changed
        let edited = unlines (foldl replace (lines str) changed)
        edited <$ parseConfig edited
    where
        current = settingValues str
        changed = [(n, v) | (n, v) <- new, lookup n current /= Just v]
        replace ls (n, v) = case findIndices ((== Just n) . fmap fst . settingLine) ls of
            [] -> ls ++ [settingText n v]
            is -> [if i == last is then rewrite l else l | (i, l) <- zip [0 :: Int ..] ls]
            where
                rewrite l =
                    let (name, rest) = break (== '=') l
                        comment = dropWhile (/= '#') rest
                     in settingText (dropWhileEnd isSpace name) v ++ (if null comment then "" else " " ++ comment)

-- | Read a curve: points like @0.5:0 1.5:1@, inputs increasing from zero,
-- or a multiplier with a curve like @1:6, curve 40@, given the end of the
-- axis's view. Older files say @precision@ for @curve@.
parseCurve :: Double -> String -> Either String Curve
parseCurve range value = case splitOn ',' value of
    [points] -> Points <$> parsePoints points
    [points, extra] -> do
        m <- case parsePoints points of
            Right [(i, o)] | o > 0 -> Right (o / i)
            Right _ -> Left "curve needs one point above 0, like 1:6, curve 40"
            Left err -> Left err
        p <- case words extra of
            [word, n] | word `elem` ["curve", "precision"] -> parseKnob "curve" n
            _ -> Left ("expected curve and a number, not " ++ show (trim extra))
        Right (Expo (Multiplier m p range))
    _ -> Left "a response has at most one comma, before its curve"

parsePoints :: String -> Either String [(Double, Double)]
parsePoints value = do
    points <- traverse point (words value)
    let inputs = map fst points
    if null points
        then Left "a curve needs at least one input:output point"
        else
            if or (zipWith (>=) (0 : inputs) inputs) || any ((< 0) . fst) points
                then Left "curve inputs must be positive and increasing"
                else Right points
    where
        point w = case break (== ':') w of
            (i, ':' : o) | Just a <- parseNumber i, Just b <- parseNumber o -> Right (a, b)
            _ -> Left ("expected input:output, not " ++ show w)

renderCurve :: Curve -> String
renderCurve (Points points) = unwords [renderNumber a ++ ":" ++ renderNumber b | (a, b) <- points]
renderCurve (Expo e) = "1:" ++ renderNumber (factor e) ++ ", curve " ++ renderNumber (precision e)

-- | Read a smoothing knob, a number from 0 to 100.
parseKnob :: String -> String -> Either String Double
parseKnob name value = case parseNumber value of
    Just v | v >= 0, v <= 100 -> Right v
    _ -> Left (name ++ " is a number from 0 to 100")

-- | Read bindings separated by commas, such as
-- @F12, Throttle - HOTAS Warthog button 23 hold@, or none from an empty
-- value.
parseBindings :: String -> Either String [Binding]
parseBindings value
    | all isSpace value = Right []
    | otherwise = traverse parseBinding (splitOn ',' value)

-- | Bindings as a settings file lists them, separated by commas.
renderBindings :: [Binding] -> String
renderBindings = intercalate ", " . map renderBinding

-- | Read a binding: a key or button as 'parseKeyOrButton' reads one, and perhaps
-- after it the way of pressing it, @tap@, @hold@ or @double@; a tap if
-- none is written.
parseBinding :: String -> Either String Binding
parseBinding s = case lookup (map toLower (reverse final)) gestures of
    Just g | not (all isSpace before) -> (`Binding` g) <$> parseKeyOrButton (reverse before)
    _ -> (`Binding` Tap) <$> parseKeyOrButton s
    where
        (final, before) = break isSpace (dropWhile isSpace (reverse s))
        gestures = [(renderGesture g, g) | g <- [minBound ..]]

-- | A binding as 'parseBinding' reads it, such as @Ctrl+F12@ or
-- @T.16000M button 3 hold@: a tap is left unsaid.
renderBinding :: Binding -> String
renderBinding (Binding i Tap) = renderKeyOrButton i
renderBinding (Binding i g) = renderKeyOrButton i ++ " " ++ renderGesture g

renderGesture :: Gesture -> String
renderGesture Tap = "tap"
renderGesture Hold = "hold"
renderGesture Double = "double"

-- | Read a key or mouse button such as @Ctrl+Shift+F12@ or @Mouse4@,
-- modifiers then one key, or a joystick button such as @Throttle - HOTAS Warthog (2) button 23@.
parseKeyOrButton :: String -> Either String KeyOrButton
parseKeyOrButton s = case joystickButton (trim s) of
    Just (name, number) -> do
        j <- parseJoystick name
        n <- case number of
            Just n | n >= 1, n <= toInteger maxButton -> Right (fromInteger n)
            _ -> Left ("joystick buttons are numbered from 1 to " ++ show maxButton)
        Right (JoystickButton j n)
    Nothing -> case unsnoc (splitPlus s) of
        Nothing -> Left "empty key binding"
        Just (held, k) -> do
            mods <- traverse modifier held
            case lookupKey k of
                Just (canonical, _) -> Right (Key (heldInOrder mods) canonical)
                Nothing
                    | map toLower k `elem` ["mouseleft", "mouseright", "mouse1", "mouse2"] ->
                        Left "the mouse buttons to bind are MouseMiddle, Mouse4, and Mouse5"
                    | otherwise -> Left ("unknown key " ++ show k)
    where
        splitPlus str = case break (== '+') str of
            (a, []) -> [trim a | not (all isSpace a)]
            (a, _ : rest) -> trim a : splitPlus rest
        modifier m = case map toLower m of
            "ctrl" -> Right Ctrl
            "control" -> Right Ctrl
            "alt" -> Right Alt
            "shift" -> Right Shift
            "win" -> Right Win
            _ -> Left ("unknown modifier " ++ show m)

-- | A key or button as 'parseKeyOrButton' reads it, such as @Ctrl+F12@ or
-- @T.16000M button 3@.
renderKeyOrButton :: KeyOrButton -> String
renderKeyOrButton (Key mods k) = intercalate "+" (map renderModifier (heldInOrder mods) ++ [k])
renderKeyOrButton (JoystickButton j n) = renderJoystick j ++ " button " ++ renderNatural (toInteger n)

-- | Split a binding ending in @button N@ into the joystick's name and the
-- button number, if it has one.
joystickButton :: String -> Maybe (String, Maybe Integer)
joystickButton s =
    let (number, beforeNumber) = span isDigit (reverse s)
        (gap, beforeGap) = span isSpace beforeNumber
        (word, name) = splitAt (length "button") beforeGap
     in if map toLower (reverse word) == "button" && all isSpace (take 1 name) && (not (null gap) || null number)
            then Just (trimReversed name, if null number then Nothing else Just (decimal (reverse number)))
            else Nothing

-- | Read a joystick's name, perhaps followed by which of those with that
-- name it is, as in @Throttle - HOTAS Warthog (2)@.
parseJoystick :: String -> Either String Joystick
parseJoystick name = case reverse name of
    [] -> Left "name the joystick, like Throttle - HOTAS Warthog button 23"
    ')' : rest
        | (index@(_ : _), '(' : beforeIndex) <- span isDigit rest
        , let n = decimal (reverse index)
        , n >= 1
        , not (null (trim beforeIndex)) ->
            Right (Joystick (trimReversed beforeIndex) (fromInteger n))
    _ -> Right (Joystick name 1)

-- | A joystick's name, with its number in brackets if it isn't the first
-- of that name.
renderJoystick :: Joystick -> String
renderJoystick (Joystick name index) =
    name ++ (if index > 1 then " (" ++ renderNatural (toInteger index) ++ ")" else "")

-- | The modifier flags Windows' RegisterHotKey takes.
modifierMask :: [Modifier] -> Int
modifierMask mods = foldl (.|.) 0 (map modifierBit mods)

modifierBit :: Modifier -> Int
modifierBit Alt = 0x1
modifierBit Ctrl = 0x2
modifierBit Shift = 0x4
modifierBit Win = 0x8

-- | The key for RegisterHotKey's modifier flags and a virtual-key code;
-- Nothing if the key has no name here.
keyFromCodes :: Int -> Int -> Maybe KeyOrButton
keyFromCodes mask vk = case [name | (name, code) <- keys, code == vk] of
    name : _ -> Just (Key [m | m <- [minBound ..], mask .&. modifierBit m /= 0] name)
    [] -> Nothing

-- | The Windows virtual-key code of a key.
virtualKey :: String -> Int
virtualKey k = maybe 0 snd (lookupKey k)

-- | A key's canonical name and virtual-key code, ignoring case.
lookupKey :: String -> Maybe (String, Int)
lookupKey k = lookup (map toLower k) keysByLowerCase

-- | 'keys' by their names in lower case.
keysByLowerCase :: [(String, (String, Int))]
keysByLowerCase = [(map toLower name, kv) | kv@(name, _) <- keys]

keys :: [(String, Int)]
keys =
    [("F" ++ renderNatural (toInteger n), 0x6F + n) | n <- [1 .. 24]]
        ++ [([c], fromEnum c) | c <- ['A' .. 'Z'] ++ ['0' .. '9']]
        ++ [("NumPad" ++ renderNatural (toInteger n), 0x60 + n) | n <- [0 .. 9]]
        ++ [ ("NumPadMultiply", 0x6A)
           , ("NumPadAdd", 0x6B)
           , ("NumPadSubtract", 0x6D)
           , ("NumPadDecimal", 0x6E)
           , ("NumPadDivide", 0x6F)
           , ("Pause", 0x13)
           , ("ScrollLock", 0x91)
           , ("Insert", 0x2D)
           , ("Delete", 0x2E)
           , ("Home", 0x24)
           , ("End", 0x23)
           , ("PageUp", 0x21)
           , ("PageDown", 0x22)
           , ("Space", 0x20)
           , ("Up", 0x26)
           , ("Down", 0x28)
           , ("Left", 0x25)
           , ("Right", 0x27)
             -- Mouse buttons, by their virtual-key codes.
           , ("MouseMiddle", 0x04)
           , ("Mouse4", 0x05)
           , ("Mouse5", 0x06)
           ]

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

-- | Text given backwards, the right way round and trimmed.
trimReversed :: String -> String
trimReversed = dropWhile isSpace . reverse . dropWhile isSpace

splitOn :: Char -> String -> [String]
splitOn c = go []
    where
        -- The piece so far, backwards.
        go piece [] = [reverse piece]
        go piece (x : rest)
            | x == c = reverse piece : go [] rest
            | otherwise = go (x : piece) rest

-- | The number a string of decimal digits spells.
decimal :: String -> Integer
decimal = foldl (\acc d -> acc * 10 + toInteger (digitToInt d)) 0
