-- | The key simulations, run with clips of other shapes and looks than the
-- points the other simulations track.
module Test.Clips (simulations) where

import Control.Monad (forM_)
import Test.Tasty (TestTree)

import Test.Check
import Test.Simulation
import TrackKat.Calibration
import TrackKat.Linear
import TrackKat.Pose
import TrackKat.Synth
import TrackKat.Tracker

-- | Each simulation runs with those clips where it shows something new; the
-- slow ones with fewer, and at 60 frames a second where that shows as much.
-- What they found is in the backlog.
simulations :: TestTree
simulations = group "Clips" $ do
    forM_ [userTabs, unbentTabs, scaleneTabs] sweep
    -- (The user's clip learns them in "Test.Mount", mounted otherwise.)
    forM_ [scaleneTabs] learning
    forM_ [userTabs, scaleneTabs] lookingUp
  where
    named (Subject name _ _) what = name ++ ": " ++ what
    seen = headPose userCamera
    -- A slow sweep through everything a head does, at 60 frames a second.
    sweep s@(Subject _ m _) = do
        let c = subjectClip s
            sweeping = [(t, seen (clipWear c) (40 * sin (2 * pi * t / 7)) (25 * sin (2 * pi * t / 5.3)) (20 * sin (2 * pi * t / 4.1)), allLit) | t <- framesAt 60 20]
            (_, sweptRows) = trackFramesEvents m (clipFrames c 0 sweeping)
            swept = map fst sweptRows
            stepSizes = zipWith (\(_, _, _, a) (_, _, _, b) -> maybe 0 fst (poseError <$> a <*> b)) swept (drop 1 swept)
        checkShowing (named s "sweep") (show (summed swept, maximum stepSizes, corrections sweptRows)) $
            null (corrections sweptRows)
                && lostCount swept == 0
                && fst (worstError (unmerged swept)) < 1
                && fst (worstError swept) < 4
                && snd (worstError swept) < 20
                && maximum stepSizes < 3
    -- The level and the pivot learnt from a minute of glancing about, at
    -- 60 frames a second. Glancing that also nods and rolls teaches the
    -- level in a minute to within about half a degree.
    learning s@(Subject _ m _) = do
        let c = subjectClip s
            glancing = [(t, seen (clipWear c) (glanceYaw t) (glancePitch t) (glanceRoll t), allLit) | t <- framesAt 60 60]
            cal = trackerCalibration (fst (trackFramesEvents m (clipFrames c 0.2 glancing)))
            (down, right) = cameraTilt (estimatedLevel cal)
            pivotOff = estimatedPivot cal ^-^ pivotInClip (clipWear c)
        checkShowing (named s "level and pivot learnt: camera") (show (down, right) ++ " down and right, pivot off by " ++ show pivotOff) $
            abs (down - camDown userCamera) < 1 && abs right < 2 && norm pivotOff < 5
    -- Looking up, the top reflector out of sight beside a lower one: lost
    -- after a while, and followed when all three are back.
    lookingUp s@(Subject _ m _) = do
        let c = subjectClip s
            held t
                | t < 2 = (raised (seen (clipWear c) 0 0 0), allLit)
                | t < 22 = (raised (seen (clipWear c) 5 (-25) 0), (1, 1, 0))
                | otherwise = (raised (seen (clipWear c) (glance 0 (t - 22)) 0 0), allLit)
            pairRows = trackFrames m (clipFrames c 1 [(t, pose, l) | t <- framesAt 30 26, let (pose, l) = held t])
            pairTracked = [t | (t, _, Tracked{}, _) <- after 5 pairRows, t < 22]
            pairBack = after 23 pairRows
        checkShowing (named s "looking up with the lower pair in view, tracked for") (show (length pairTracked) ++ " frames, then " ++ show (summed pairBack)) $
            null pairTracked && lostCount pairBack == 0 && fst (worstError pairBack) < 1.5
