-- | The clip's shape learnt from how the head moves.
module Test.Shape (simulations) where

import Control.Monad (forM_)
import Test.Tasty (TestTree)

import Test.Check
import Test.Simulation
import TrackKat.Config
import TrackKat.Pose
import TrackKat.Shape
import TrackKat.Synth

simulations :: TestTree
simulations = group "Shape" $ do
    -- The clip's shape from how the head moves (see Note [Clip shape from
    -- movement] in TrackKat.Shape): glancing at 60 frames a second, the
    -- reflectors tape on tabs as Synth shows them, seen with 0.2 px of
    -- noise, for as long as it takes to be sure (a minute of windows of
    -- turning taken, see 'confidence'). Other than configured, the clip
    -- shows its true shape, scaled to the configured left to right
    -- distance, nearer than 'difference' tells shapes apart; as configured,
    -- it is found so.
    let configured = clipModel (clip defaultConfig)
        tapeShown truth pose = case tapeDiscs defaultIntrinsics truth allLit pose of
            [(left, _), (right, _), (top, _)] -> Just (left, right, top)
            _ -> Nothing
        shapeCases =
            [ ("scalene, 75 120 114", (75, 120, 114), (112, 106.4), Different)
            , ("as configured", (70, 110, 110), (110, 110), AsConfigured)
            ]
    forM_ shapeCases $ \(name, (lr, lt, rt), (wantLt, wantRt), want) -> do
        let truth = maybe (error "shape") clipModel (clipShape lr lt rt)
            (learner, told) = shapeLearnt 60 80 (tapeShown truth) configured
            estimated = shapeEstimate learner
            (_, gotLt, gotRt) = maybe (0, 0, 0) (wornDistances . estimatedModel) estimated
        checkShowing ("the clip's shape, " ++ name ++ ", estimated") (describeShapeSoFar learner) $
            fmap confidence estimated == Just Sure
                && abs (gotLt - wantLt) < 1.5
                && abs (gotRt - wantRt) < 1.5
                && fmap difference estimated == Just want
        checkShowing ("the clip's shape, " ++ name ++ ", told as " ++ show want) (show (map describeShape told)) $
            not (null told) && all ((== want) . difference) told
