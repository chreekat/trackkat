-- | The old tracker's tests (see Note [The old tracker] in
-- "TrackKat.Old.Tracker"), in the same two groups as the tests' own.
module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Test.Old.Branch
import qualified Test.Old.Clips
import qualified Test.Old.Following
import qualified Test.Old.Gen
import qualified Test.Old.Lights
import qualified Test.Old.Match
import qualified Test.Old.Mount
import qualified Test.Old.Shape
import qualified Test.Old.Tracker
import qualified Test.Old.Visibility

main :: IO ()
main =
    defaultMain $
        testGroup
            "the old tracker"
            [ testGroup
                "unit"
                [ Test.Old.Gen.shrinks
                , Test.Old.Match.tests
                , Test.Old.Tracker.tests
                ]
            , testGroup
                "simulation"
                [ Test.Old.Tracker.simulations
                , Test.Old.Following.simulations
                , Test.Old.Branch.simulations
                , Test.Old.Lights.simulations
                , Test.Old.Shape.simulations
                , Test.Old.Clips.simulations
                , Test.Old.Mount.simulations
                , Test.Old.Visibility.simulations
                ]
            ]
