-- | What the response's controls show of each axis's curve.
module Test.UI.Response (tests) where

import Test.Tasty (TestTree)

import Test.Check (check, group)
import TrackKat.UI.Response

tests :: TestTree
tests = group "Response controls" $ do
    check "a multiplier shows as itself, with its curve rounded and the reach it gives" $
        map (curveShown Yaw) ["1:6", "1:6, curve 40.5", "2:3"]
            == [ CurveShown (Just "6") 0 "30° turn looks behind"
               , CurveShown (Just "6") 41 "30° turn looks behind"
               , CurveShown (Just "1.5") 0 "120° turn looks behind"
               ]
    check "a translation's reach is in millimetres, to a tenth below ten" $
        map (noteShown . curveShown X) ["1:4", "1:40"] == ["75 mm lean moves 300 mm", "7.5 mm lean moves 300 mm"]
    check "points show at their overall slope, with no curve" $
        curveShown Pitch "10:10 45:120" == CurveShown (Just "2.67") 0 "Custom, by points"
    check "text that isn't a curve leaves the multiplier as it was" $
        curveShown Roll "1:six" == CurveShown Nothing 0 "Can't read this text"
    check "a multiplier and curve are written as the settings file has them" $
        map (uncurry multiplierText) [(6, 40), (1.5, 0), (2 / 3, 10)] == ["1:6, curve 40", "1:1.5", "1:0.67, curve 10"]
    check "a typed multiplier is a number above 0, up to 1000" $
        map typedMultiplier ["6", " 2.5 ", "0", "-1", "1001", "six", ""]
            == [Just 6, Just 2.5, Nothing, Nothing, Nothing, Nothing, Nothing]
    check "the arrows step a multiplier to the next half, no lower than a half" $
        map
            (uncurry stepMultiplier)
            [(StepUp, 1.3), (StepDown, 1.3), (StepUp, 1.5), (StepDown, 1.5), (StepDown, 0.5), (StepDown, 0.2)]
            == [1.5, 1, 2, 1, 0.5, 0.5]
    check "the multiplier to change is the one typed, else the curve's, else 1" $
        [ multiplierToChange Yaw "3" "1:6"
        , multiplierToChange Yaw "x" "1:6, curve 40"
        , multiplierToChange Yaw "x" "10:10 45:120"
        , multiplierToChange Yaw "x" "1:six"
        ]
            == [3, 6, 120 / 45, 1]
