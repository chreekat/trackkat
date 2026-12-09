-- | Hypotheses about a frame weighed against each other: a pose that can't
-- continue the last is taken afresh in the very frame, a pose taken onto a
-- wrong blob gives way to a better one, at once or once the frames have
-- said so for long enough, and what goes by continuity carries on for a
-- pose that continues or resumes one, and starts over for one come afresh.
module Test.Following (simulations) where

import Data.List (isPrefixOf)
import Test.Tasty (TestTree)

import Test.Check
import Test.Simulation
import TrackKat.Linear
import TrackKat.Pose
import TrackKat.Synth
import TrackKat.Term (Finding (..), Name (..), Score (..))
import TrackKat.Tracker

simulations :: TestTree
simulations = group "Following" $ do
    -- How each frame after the first was made out, that wasn't by
    -- continuing the last pose where it predicted the reflectors.
    let ways rows =
            [ (t, way)
            | (t, _, Tracked{outChosen = Chosen way picking _ _}, _) <- rows
            , (way, picking) /= (Continued, ByPrediction)
            , t > 0
            ]
        -- Glancing about from 4.5 s into the glance, turned by the given
        -- yaw.
        glancingBy turn t =
            headSeen bentWorn (turn + 25 * sin (2 * pi * (t + 4.5) / 2.5)) (10 * sin (2 * pi * (t + 4.5) / 3.7)) 0
        glancing = glancingBy 0
        tracking frames = map fst (snd (trackFramesEvents clipBent frames))

    -- The scores hypotheses are compared by: a frame after a pose, a pose
    -- come afresh has some 25 nats less room than one that continues it
    -- has.
    let judgedBy name rows =
            [ nats (findingScore f)
            | (_, _, Tracked{outChosen = Chosen Appeared _ _ _, outJudged = judged}, _) <- rows
            , f <- judged
            , brief (findingName f) == name
            ]

    -- A fast turn, 200 degrees a second, with one frame showing the clip
    -- where it was 15 degrees back: that frame is taken as it shows, a
    -- turn a head could just make, and so is the next, back again. No
    -- frame is lost.
    let turning t = headSeen bentWorn (-40 + 200 * max 0 (min 0.4 (t - 1))) 0 0
        stale =
            trackFrames
                clipBent
                [ ( t
                  , turning t
                  , renderDiscs
                        (pointDiscs defaultIntrinsics clipBent allLit (turning (if i == 150 then t - 0.075 else t)))
                  )
                | (i, t) <- zip [0 :: Int ..] (at120 2)
                ]
    checkShowing "a frame of the clip where it was a moment before, in a fast turn, costs" (show (lostCount stale) ++ " frames, then " ++ show (ways (after 1.25 stale))) $
        lostCount stale == 0
            && all ((== Continued) . snd) (ways (after 1.25 stale))
            && fst (worstError (after 1.27 stale)) < 1

    -- A head jumping 40 degrees: come afresh there, in the very frame.
    let leaping t = if t < 1.5 then glancing t else glancingBy 40 t
        leaptRows =
            tracking
                [(t, leaping t, renderDiscs (pointDiscs defaultIntrinsics clipBent allLit (leaping t))) | t <- at120 2]
    checkShowing "a jump come afresh" (show (ways leaptRows)) $
        map snd (ways leaptRows) == [Appeared]
            && all ((< 1.53) . fst) (ways leaptRows)
            && lostCount leaptRows == 0
    checkShowing "a pose come afresh a frame or two on has room of" (show (take 1 (judgedBy "room" (after 1.5 leaptRows))) ++ " nats") $
        case judgedBy "room" (after 1.5 leaptRows) of
            cost : _ -> cost < -20 && cost > -32
            [] -> False

    -- The clip seen elsewhere for three frames, none of its reflectors
    -- where they were, and then back: tracked there, and resumed where it
    -- was.
    let elsewhere = let Pose r p = headSeen bentWorn 40 0 0 in Pose r (p ^+^ V3 150 0 0)
        shown i t = if i >= 180 && i < 183 then elsewhere else glancing t
        visitedRows =
            tracking
                [ (t, shown i t, renderDiscs (pointDiscs defaultIntrinsics clipBent allLit (shown i t)))
                | (i, t) <- zip [0 :: Int ..] (at120 2)
                ]
    checkShowing "the clip elsewhere for three frames and back" (show (ways visitedRows)) $
        map snd (ways visitedRows) == [Appeared, Resumed]
            && lostCount visitedRows == 0
            && fst (worstError visitedRows) < 1

    -- One frame of the clip 40 degrees away: every blob of it fits the
    -- clip there and none fits it where it was, so it is taken as come
    -- afresh there, and resumed where it was in the next.
    let blinkRows =
            tracking
                [ ( t
                  , glancing t
                  , renderDiscs
                        ( pointDiscs
                            defaultIntrinsics
                            clipBent
                            allLit
                            (if i == 180 then headSeen bentWorn 40 0 0 else glancing t)
                        )
                  )
                | (i, t) <- zip [0 :: Int ..] (at120 2)
                ]
    checkShowing "a frame of the clip turned away is taken as it shows, and resumed" (show (ways blinkRows)) $
        lostCount blinkRows == 0
            && map snd (ways blinkRows) == [Appeared, Resumed]
            && fst (worstError (after 1.51 blinkRows)) < 1

    -- Dim reflectors, half their usual width. As the top one goes dark
    -- for six frames, a light three quarters its width comes on 8 pixels
    -- from it: the light is taken for the reflector, a blob being there
    -- and no other, though smaller than the reflector was learnt to be.
    -- When the reflector shows again, the three reflectors are the sizes
    -- they were, and a few frames of that outscore keeping to the light.
    let dim lit pose = [(p, 0.5 * r) | (p, r) <- pointDiscs defaultIntrinsics clipBent lit pose]
        (topAt, topWidth) = dim allLit (glancing 1.5) !! 2
        light width t = [((fst topAt + 8, snd topAt), width * topWidth) | t >= 1.5]
        caughtBy width dark seconds =
            tracking
                [ ( t
                  , glancing t
                  , renderDiscs (light width t ++ dim (1, 1, if t >= 1.5 && t < 1.5 + dark then 0 else 1) (glancing t))
                  )
                | t <- at120 seconds
                ]
        caughtRows = caughtBy 0.74 0.05 2
        wrongFrom rows = [t | (t, truth, Tracked{}, Just p) <- rows, fst (poseError truth p) > 5]
    checkShowing "taken onto a light by a reflector gone dark" (show (worstError [r | r@(t, _, _, _) <- caughtRows, t >= 1.5, t < 1.55]) ++ ", and back when the reflector shows: wrong at " ++ show (wrongFrom caughtRows) ++ ", then " ++ show (summed (after 1.6 caughtRows))) $
        fst (worstError [r | r@(t, _, _, _) <- caughtRows, t >= 1.5, t < 1.55]) > 5
            && all (< 1.58) (wrongFrom caughtRows)
            && fst (worstError (after 1.6 caughtRows)) < 1
            && lostCount caughtRows == 0

    -- The light as big as the reflector, and the reflector dark for half
    -- a second: when it shows again nothing in one frame says which three
    -- blobs are the clip. As the head turns on, the pose kept to the
    -- light fits the sizes learnt worse than the three reflectors do,
    -- frame after frame, and that doubt adds up until they win.
    let doubtedRows = caughtBy 1 0.5 3.5
        doubts =
            [ nats (findingScore f)
            | (_, _, Tracked{outChosen = Chosen Appeared _ _ _, outJudged = judged}, _) <- after 2 doubtedRows
            , f <- judged
            , brief (findingName f) == "doubt"
            ]
    checkShowing "a light as big as the reflector is left once the frames have said so for long enough" (show (take 1 (reverse (wrongFrom doubtedRows))) ++ " s, on doubt of " ++ show (take 1 doubts) ++ " nats") $
        not (null doubts)
            && all (> 0) doubts
            && all (< 3) (wrongFrom doubtedRows)
            && fst (worstError (after 3 doubtedRows)) < 1
            && lostCount doubtedRows == 0
    checkShowing "said to a developer" (concat (take 1 [explainChosen chosen | (_, _, Tracked{outChosen = chosen@(Chosen Appeared _ _ _)}, _) <- after 2 doubtedRows])) $
        any
            ("afresh by layout " `isPrefixOf`)
            [ explainChosen chosen
            | (_, _, Tracked{outChosen = chosen@(Chosen Appeared _ _ _)}, _) <- after 2 doubtedRows
            ]

    -- A lamp coming on beside a glancing head: the clip continues as
    -- predicted throughout.
    let lampRows =
            tracking
                [ ( t
                  , glancing t
                  , renderDiscs
                        ([((500, 100), 14) | t >= 1] ++ pointDiscs defaultIntrinsics clipBent allLit (glancing t))
                  )
                | t <- at30 4
                ]
    checkShowing "glancing beside a lamp, the clip continues as predicted" (show (length (ways (after 0.01 lampRows)))) $
        null (ways (after 0.01 lampRows)) && lostCount lampRows == 0
