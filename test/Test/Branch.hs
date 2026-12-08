-- | Mirror images: told apart by how the head turns, a pose at a time
-- (see "TrackKat.Branch"); and a pose tracked on one, corrected.
module Test.Branch (tests, simulations) where

import Control.Monad (forM_)
import Data.List (mapAccumL)
import Data.Maybe (catMaybes)
import Test.Tasty (TestTree)
import Text.Printf (printf)

import Test.Check
import Test.Simulation
import TrackKat.Belief (inChance)
import TrackKat.Branch (Clarity (..), Correction (..), branchEvidence, newBranch)
import TrackKat.Calibration
import TrackKat.Linear
import TrackKat.Match (Kind (..), Sight (..))
import TrackKat.Pose
import TrackKat.Synth
import TrackKat.Tracker
import TrackKat.Tracker.Mirror (Centre (..), Told (..), tellApart)
import TrackKat.World (clockAt, inSeconds)

-- | Poses of a head turning about its neck, and their mirror images, told
-- apart frame by frame, at 30 frames a second: glancing about with the
-- clip worn as in the simulations of slipping onto the mirror image and of
-- starting on it, and as the user wears it, each going by the standard
-- mounting's pivot, as before any is learnt, and by the neck's.
tests :: TestTree
tests = group "Branch" $ do
    let glancings = [Glancing 20 30 pivot | pivot <- [Standard, Neck]] ++ [Glancing 0 worn pivot | worn <- [60, bentWorn], pivot <- [Standard, Neck]]
        glancingFor sway g seconds = [(t, sway t (glancing g t)) | t <- framesAt 30 seconds]
    forM_ glancings $ \g -> do
        let (fixes, _) = tellingApart Clear OnMirror (glancePivot g) (glancingFor (const id) g 6)
        checkShowing (describeGlancing g ++ ": its mirror image corrected once, after two windows of turning and within 2.5 s") (show fixes) $ case fixes of
            [t] -> t >= 2 * inSeconds windowSeconds && t < 2.5
            _ -> False
        let (swayFixes, _) = tellingApart Clear OnHead (glancePivot g) (glancingFor swayed g 6)
        checkShowing (describeGlancing g ++ ", the body swaying, the head's pose never corrected") (show swayFixes) $ null swayFixes
        let (doubtfulFixes, evidence) = tellingApart Doubtful OnMirror (glancePivot g) (glancingFor (const id) g 3)
        checkShowing (describeGlancing g ++ ": frames that show the reflectors doubtfully say nothing of which pose is the head's") (show (doubtfulFixes, evidence)) $
            null doubtfulFixes && evTrackedMirrored evidence == evTrackedMirrored (branchEvidence (newBranch clipBent))
    -- Fidgeting about one pose, nodding a little: windows that end in about
    -- the same pose count for no more than one window, however many there
    -- are.
    forM_ [Fidgeting worn pivot | worn <- [60, bentWorn], pivot <- [Standard, Neck]] $ \f -> do
        let (fixes, evidence) = tellingApart Clear OnHead (fidgetPivot f) [(t, fidgetingAbout f t) | t <- framesAt 30 8]
            -- TrackKat.Branch's windowWeight, in nats, from even odds.
            oneWindow = 1 / (1 + exp (negate 3))
            mirrored = inChance (evTrackedMirrored evidence)
        checkShowing (describeFidgeting f ++ ": counted as one window of turning") (show evidence) $
            null fixes && mirrored < 0.5 && mirrored >= 1 - oneWindow - 1e-9

-- | Which of a pose and its mirror image tracking is on.
data On = OnHead | OnMirror

-- | Frames of a head's true poses told apart one after another from
-- nothing believed, each seen as clearly as given, tracking on the pose
-- given of each and its mirror image until a correction switches it: the
-- times of the corrections, and what is believed after the last frame.
tellingApart :: Clarity -> On -> V3 -> [(Double, Pose)] -> ([Double], Evidence)
tellingApart clear start pivot frames = (catMaybes fixes, branchEvidence (centreBelief end))
  where
    ((_, end), fixes) = mapAccumL frame (start, Centre Nothing (newBranch clipBent)) frames
    frame (on, centre) (t, truth) =
        let told = tellApart defaultIntrinsics clipBent pivot (clockAt t) clear (tracked on truth) (pure (Just (Sight (0, 0) 100 Whole))) centre
            on' = if toldCorrection told `elem` [MirrorTracked, MirrorBoth] then switched on else on
         in ((on', toldCentre told), if toldCorrection told == MirrorNeither then Nothing else Just t)
    tracked OnHead truth = truth
    tracked OnMirror truth = maybe (error "no mirror image") id (mirrorPose defaultIntrinsics clipBent truth)
    switched OnHead = OnMirror
    switched OnMirror = OnHead

-- | The pivot the tracker goes by: the standard mounting's, or the neck's.
data PivotGoneBy = Standard | Neck
    deriving (Show)

sayPivot :: PivotGoneBy -> String
sayPivot Standard = "going by the standard mounting's pivot"
sayPivot Neck = "going by the neck's"

-- | The pivot gone by, in the axes of a clip worn so.
goneBy :: PivotGoneBy -> Wear -> V3
goneBy Standard _ = mountPivot standardMounting
goneBy Neck wear = pivotInClip wear

-- | A head glancing left and right (see 'glance'), its pitch held at so
-- many degrees, the clip worn pitched by so many (see 'wornPitched'), and
-- the pivot the tracker goes by.
data Glancing = Glancing Double Double PivotGoneBy
    deriving (Show)

glancing :: Glancing -> Double -> Pose
glancing (Glancing held worn _) t = headSeen worn (glance 0 t) held 0

describeGlancing :: Glancing -> String
describeGlancing (Glancing held worn pivot) = printf "glancing, nodded %.0f, the clip worn pitched %.0f, %s" held worn (sayPivot pivot)

glancePivot :: Glancing -> V3
glancePivot (Glancing _ worn pivot) = goneBy pivot (wornPitched worn)

-- | A pose moved as a body sways at a time: by tens of mm, across the
-- camera and toward it, faster than the world's 'bodySway'.
swayed :: Double -> Pose -> Pose
swayed t (Pose r at) = Pose r (at ^+^ mulMV (rodrigues (V3 (deg 12) 0 0)) (V3 (30 * sin (2 * pi * t / 3.7)) 0 (20 * sin (2 * pi * t / 5.3))))

-- | A head facing 10 degrees to the side, fidgeting 5 degrees each way
-- and nodding 3, the clip worn pitched by so many degrees, and the pivot
-- the tracker goes by.
data Fidgeting = Fidgeting Double PivotGoneBy
    deriving (Show)

fidgetingAbout :: Fidgeting -> Double -> Pose
fidgetingAbout (Fidgeting worn _) t = headSeen worn (10 + 5 * sin (2 * pi * t / 1.1)) (3 * sin (2 * pi * t / 1.7)) 0

describeFidgeting :: Fidgeting -> String
describeFidgeting (Fidgeting worn pivot) = printf "fidgeting, the clip worn pitched %.0f, %s" worn (sayPivot pivot)

fidgetPivot :: Fidgeting -> V3
fidgetPivot (Fidgeting worn pivot) = goneBy pivot (wornPitched worn)

simulations :: TestTree
simulations = group "Branch" $ do
    -- Mirror images. A brief loss of the clip while nodding through where
    -- its triangle squarely faces the camera: found again, it is solved
    -- onto the mirror image, on which yaw and pitch are reversed, and
    -- tracked there. Glancing about shows the mistake, and it is corrected.
    let (slipTracker, slipRows) = trackNoisy clipBent 0.2 slipping
        slipped = map fst slipRows
        slipFixed = lastMirrored slipped
    checkShowing "found again on the mirror image" (show (length (filter isMirrored slipped))) $ any isMirrored (after 2.2 slipped)
    checkShowing "mirror image corrected after" (show (slipFixed - 3) ++ " s of glancing") $ slipFixed < 3 + 2.5
    checkShowing "corrected once" (show (corrections slipRows)) $ length (corrections slipRows) == 1
    -- Corrected, what is reported is what it would have been had the clip
    -- not been lost.
    let unhidden = map fst (snd (trackNoisy clipBent 0.2 [(t, pose, allLit) | (t, pose, _) <- slipping]))
        reported rows = [(t, (yaw hp, pitch hp)) | (t, _, Tracked{outPose = hp}, _) <- after (slipFixed + 0.1) rows]
        reportDifference = maximum (0 : zipWith (\(_, (y, p)) (_, (y', p')) -> max (abs (y - y')) (abs (p - p'))) (reported slipped) (reported unhidden))
    checkShowing "then followed" (show (summed (after (slipFixed + 0.1) slipped), reportDifference)) $
        lostCount (after 2.3 slipped) == 0
            && fst (worstError (after (slipFixed + 0.1) slipped)) < 1.5
            && reportDifference < 0.5
    checkShowing "pivot learnt while tracking is plausible" (show (estimatedPivot (trackerCalibration slipTracker))) $
        plausibleCalibration clipBent (trackerCalibration slipTracker)

    -- Started on the mirror image: the post bent upright enough that, worn
    -- so, the top reflector is nearer the camera than the lower ones, while
    -- a cold start takes it to lean back. Glancing about doesn't bring the
    -- tracking round to the head's pose by itself.
    let uprightTurn t = (glance 0.5 t, 5 * sin (2 * pi * t / 4))
        upright = [(t, uncurry (headSeen 60) (uprightTurn t) 0, allLit) | t <- at120 10]
        (_, uprightRows) = trackNoisy clipBent 0.2 upright
        uprighted = map fst uprightRows
        uprightFixed = lastMirrored uprighted
    check "a cold start takes the mirror image" $ all isMirrored (take 60 uprighted)
    checkShowing "started on the mirror image, corrected after" (show (uprightFixed - 0.5) ++ " s of glancing") $ uprightFixed < 0.5 + 2.5
    checkShowing "and followed" (show (summed (after (uprightFixed + 0.1) uprighted), outputError uprightTurn (after (uprightFixed + 0.1) uprighted))) $
        lostCount uprighted == 0
            && fst (worstError (after (uprightFixed + 0.1) uprighted)) < 1.5
            && outputError uprightTurn (after (uprightFixed + 0.1) uprighted) < 3

    -- Swaying the body while glancing is no reason to switch. (Where the
    -- two poses meet, tracking can touch the mirror image for a frame or
    -- two, as it did before it could tell them apart.)
    let swayingHead = [(t, Pose r (placed ^+^ mulMV (rodrigues (V3 (deg 12) 0 0)) (V3 (30 * sin (2 * pi * t / 3.7)) 0 (20 * sin (2 * pi * t / 5.3)))), allLit) | t <- at120 20, let Pose r placed = headSeen 30 (glance 0 t) (8 * sin (2 * pi * t / 7)) 0]
        (_, swayRows) = trackNoisy clipBent 0.2 swayingHead
    checkShowing "swaying isn't corrected" (show (corrections swayRows, length (filter isMirrored (map fst swayRows)))) $
        null (corrections swayRows) && length (filter isMirrored (map fst swayRows)) < 12

    -- Looking down at a phone in the lap, held there fidgeting and swaying,
    -- and back: the lower reflectors break into pieces in about half the
    -- frames, a piece apart and the rest off centre. That says nothing of
    -- the mirror image: nothing is corrected while looking down, and
    -- facing the screen again the head's pose is followed.
    let eased t = let x = max 0 (min 1 (t / 1.5)) in x * x * (3 - 2 * x)
        phoneDown t = eased (t - 20) - eased (t - 35)
        fidget phase t = 0.5 * sin (2 * pi * t / 1.3 + phase) + 0.3 * sin (2 * pi * t / 0.7 + 2 * phase) + 0.2 * sin (2 * pi * t / 3.1 + 3 * phase)
        phoneTurn t
            | t < 20 = (glance 0 t + 2 * fidget 0 t, 8 * sin (2 * pi * t / 7) + 2 * fidget 1 t, 0)
            | t < 37 = (4 * fidget 2 t, 70 * phoneDown t + 3 * fidget 3 t, 2 * fidget 4 t * phoneDown t)
            | otherwise = (glance 37 t, 0, 0)
        sway t = V3 (6 * sin (2 * pi * t / 9.3)) (3 * sin (2 * pi * t / 7.1)) (8 * sin (2 * pi * t / 11.7))
        phoneFrames =
            [ (t, pose, renderDiscs (concat (zipWith (inPieces i p) [0 ..] (pointDiscs defaultIntrinsics clipBent allLit pose))))
            | (i, t) <- zip [0 ..] (at120 42)
            , let (y, p, r) = phoneTurn t
                  Pose headTurned placed = headSeen bentWorn y p r
                  pose = Pose headTurned (placed ^+^ sway t)
            ]
        (_, phoneRows) = trackFramesEvents clipBent phoneFrames
        faced = after 39 (map fst phoneRows)
    checkShowing "looking down with reflectors in pieces isn't corrected" (show (corrections phoneRows)) $ all (>= 35) (corrections phoneRows)
    checkShowing "and facing the screen again followed" (show (summed faced)) $ lostCount faced == 0 && fst (worstError faced) < 3
