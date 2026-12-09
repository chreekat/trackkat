-- | Turning camera frames into head poses, frame by frame.
--
-- A frame goes through stages, each a function of just what it reads, in
-- a module of its own under @TrackKat.Tracker@: its blobs are sorted by
-- what the still lights learnt mask ("TrackKat.Tracker.Blobs",
-- "TrackKat.Tracker.Still"); the ways of making out the clip in them are
-- gathered, near where the last pose predicts it and by their layout
-- ("TrackKat.Tracker.Follow", "TrackKat.Tracker.Layout"), each is scored
-- as a hypothesis by one account, as is the clip being away
-- ("TrackKat.Tracker.Account", with "TrackKat.Tracker.Reflectors",
-- "TrackKat.Tracker.Sizes" and "TrackKat.Tracker.Presence" for what the
-- frame shows), and the best scored is taken ("TrackKat.Tracker.Choose");
-- and what the frame showed is taken into what is kept for the next: the
-- poses to follow from ("TrackKat.Tracker.Trail"), the reflectors' sizes
-- and whether each shows, which pose is the head's
-- ("TrackKat.Tracker.Mirror"), the lights, and what learns from poses
-- ("TrackKat.Tracker.Learners"). 'step' puts them together.
module TrackKat.Tracker
    ( Tracker
    , newTracker
    , Masking (..)
    , trackerCalibration
    , trackerModel
    , trackerShape
    , trackerCentre
    , trackerPose
    , BlobRole (..)
    , trackerBlobs
    , trackerLights
    , trackerWindows
    , Request (..)
    , request
    , trackerPending
    , takingOver
    , setModel
    , setMasking
    , Event (..)
    , Outcome (..)
    , Seen (..)
    , Why (..)
    , Looking (..)
    , Reason (..)
    , Way (..)
    , Picking (..)
    , Guess (..)
    , Chosen (..)
    , Rival (..)
    , explainChosen
    , explainRivals
    , whyRejectedBy
    , sameWhy
    , describeWhy
    , explainWhy
    , Absence
    , noAbsence
    , absence
    , Learning (..)
    , NotTheClip (..)
    , Moving (..)
    , Evidence (..)
    , describeEvidence
    , describeSeen
    , describeMasked
    , describeLightIgnored
    , describeLightForgotten
    , describeLightMoved
    , findBlobs
    , step
    )
where

import Data.Foldable (toList)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)

import TrackKat.Branch
import TrackKat.Calibration
import TrackKat.Frame (Blob, Stripe)
import TrackKat.Lights (Learning (..), Masking (..), Moving (..), NotTheClip (..), lightAreas, noLights)
import TrackKat.Linear (norm)
import TrackKat.Match
import TrackKat.Pose
import TrackKat.Shape
import TrackKat.Term
import TrackKat.Tracker.Absence
import TrackKat.Tracker.Account (Known (..), Reach (..), expecting, metres)
import TrackKat.Tracker.Blobs
import TrackKat.Tracker.Choose
import TrackKat.Tracker.Follow (Showing (..), showing)
import TrackKat.Tracker.Learners
import TrackKat.Tracker.Mirror
import TrackKat.Tracker.Outcome
import TrackKat.Tracker.Presence (Presence)
import TrackKat.Tracker.Reflectors (Expect (..), presences)
import TrackKat.Tracker.Sighting
import TrackKat.Tracker.Sizes
import TrackKat.Tracker.Still
import TrackKat.Tracker.Trail
import TrackKat.World (Instant)

-- | Something the user asked for, carried out on the next tracked frame.
data Request = Recenter | Calibrate
    deriving (Eq, Show)

-- | What is kept from one frame to the next.
data Tracker = Tracker
    { trCamera :: !Intrinsics
    , trClip :: !Model
    , trTrail :: !Trail
    , trSizes :: !(Three Size)
      -- ^ what is learnt of each reflector's size, as of when the clip was
      -- last made out
    , trShowed :: !(Maybe (Three Presence, Instant))
      -- ^ whether each reflector showed when the clip was last made out,
      -- and when that was
    , trMadeOut :: !(Maybe Instant)
      -- ^ when the clip was last made out, if ever
    , trDoubt :: !Double
      -- ^ the doubt of the pose followed (see Note [Doubt] in
      -- "TrackKat.Tracker.Choose")
    , trCentre :: !Centre
    , trLearners :: !Learners
    , trStill :: !Still
    , trPending :: ![Request]
      -- ^ oldest first
    , trBlobs :: ![(Blob, BlobRole)]
      -- ^ the last frame's, all evaluated, so as not to hold on to the frames
      -- before
    }

-- | A tracker that starts from the given calibration and recenters on the
-- first frame it tracks.
newTracker :: Intrinsics -> Model -> Masking -> Calibration -> Tracker
newTracker k m masking c =
    Tracker
        k
        m
        noTrail
        (pure unlearnt)
        Nothing
        Nothing
        0
        (Centre Nothing (newBranch m))
        (newLearners m c)
        (Still masking noLights)
        [Recenter]
        []

-- | What the tracker has learnt so far.
trackerCalibration :: Tracker -> Calibration
trackerCalibration = learnerCalibration . learnersPivot . trLearners

-- | The clip tracked.
trackerModel :: Tracker -> Model
trackerModel = trClip

-- | What has been learnt of the clip's shape.
trackerShape :: Tracker -> ShapeLearner
trackerShape = learnersShape . trLearners

-- | The clip's pose at the last recenter.
trackerCentre :: Tracker -> Maybe Pose
trackerCentre = centrePose . trCentre

-- | The clip's pose in the camera's axes, as last tracked.
trackerPose :: Tracker -> Maybe Pose
trackerPose = fmap recentPose . trailRecent . trTrail

-- | The last frame's blobs, heaviest first, and what each was taken for.
trackerBlobs :: Tracker -> [(Blob, BlobRole)]
trackerBlobs = trBlobs

-- | The still lights learnt, each as the centre and radius, in pixels, of
-- the area masked around it.
trackerLights :: Tracker -> [((Double, Double), Double)]
trackerLights = lightAreas . stillLights . trStill

-- | The windows of turning weighed so far by what learns from them: for
-- the neck pivot, the clip's shape, and telling the mirror image, how
-- many were taken and how many left out, by what rejected them.
trackerWindows :: Tracker -> [(String, Tally)]
trackerWindows t =
    [ ("pivot", learnerWindows (learnersPivot (trLearners t)))
    , ("clip shape", shapeWindows (learnersShape (trLearners t)))
    , ("mirror image", branchWindows (centreBelief (trCentre t)))
    ]

-- | Learn and mask still lights, or not, from the next frame; turned off,
-- what was learnt is forgotten.
setMasking :: Masking -> Tracker -> Tracker
setMasking masking t
    | masking == stillMasking (trStill t) = t
    | otherwise = t{trStill = Still masking noLights}

-- | Ask for something, after anything already asked for, unless it
-- already is.
request :: Request -> Tracker -> Tracker
request r t
    | r `elem` trPending t = t
    | otherwise = t{trPending = trPending t ++ [r]}

-- | What has been asked for and not yet carried out, oldest first.
trackerPending :: Tracker -> [Request]
trackerPending = trPending

-- | A tracker taking over from another: centred where that one was, if it
-- was centred, the clip then at the pose given; and asked for what that
-- one was still asked for.
takingOver :: Maybe Pose -> [Request] -> Tracker -> Tracker
takingOver centre pending t = t{trCentre = (trCentre t){centrePose = centre}, trPending = pending}

-- | Track a differently shaped clip from the next frame, recentering then,
-- since the model's axes move with its shape.
setModel :: Model -> Tracker -> Tracker
setModel m t =
    request
        Recenter
        t
            { trClip = m
            , trTrail = noTrail
            , trDoubt = 0
            , trLearners = changeClipOf m (trLearners t)
            , trCentre = (trCentre t){centreBelief = newBranch m}
            }

-- | A frame as it is looked at: what the stages that take it into what is
-- kept are given of it.
data Look
    = Look
        -- | when it was seen
        Instant
        -- | its blobs, heaviest first
        [Blob]
        -- | how the lights learnt sort them
        Shown
        -- | the poses that still predict where the clip is
        Trail
        -- | what the blobs are judged against
        Known

-- | Handle one frame's stripes, seen at the given time. Pending requests
-- wait for a frame where the clip is tracked.
step :: Instant -> [Stripe] -> Tracker -> (Tracker, Outcome, [Event])
step now stripes t = case made of
    Left (why, rivals) -> unseenFrame look why rivals t{trDoubt = doubt}
    Right (chosen, sighting) -> seenFrame look chosen sighting t{trDoubt = doubt}
    where
        (doubt, made) = makeOut known now from shown
        look = Look now blobs shown from known
        blobs = findBlobs stripes
        from = stillPredicting now (trTrail t)
        -- Blobs in a still light's area are ignored, but for any where the
        -- clip is predicted to be.
        shown = sortBlobs (maskFor (trStill t) (maybe [] (reflectorsAt known . recentPose) (trailRecent from))) blobs
        known =
            Known
                { knownCamera = trCamera t
                , knownClip = trClip t
                , knownReach = Reach (appliedPivot (learnersPivot (trLearners t))) (centrePose (trCentre t))
                , knownSizes = trSizes t
                , knownShowed = trShowed t
                , knownMadeOut = trMadeOut t
                , knownDoubt = trDoubt t
                , knownLast = recentPose <$> trailRecent (trTrail t)
                }

-- | Where each reflector is, or would be, in the image at a pose.
reflectorsAt :: Known -> Pose -> [(Double, Double)]
reflectorsAt known pose = toList (seenAt (knownCamera known) (knownClip known) pose <$> reflectors)

-- | What is kept, and told, of a frame the clip wasn't made out in, for
-- the reason given, with what each hypothesis about it scored.
unseenFrame :: Look -> Why -> [Rival] -> Tracker -> (Tracker, Outcome, [Event])
unseenFrame (Look now blobs shown from known) why rivals t =
    ( t
        { trLearners = lostSightOf (trLearners t)
        , trStill = (trStill t){stillLights = lights}
        , trTrail = Trail untracked (trailLeft from)
        , trBlobs = roles (shownMask shown) [] blobs
        }
    , Lost (length (shownVisible shown)) (length (shownMasked shown)) why rivals
    , news
    )
    where
        (lights, news) = learnUnseen now blobs clipIn (trStill t)
        clipIn mask = map at (maskedClip known now (sortBlobs mask blobs))
        -- Something tracked a moment ago in a light just learnt was the
        -- light, and isn't followed.
        untracked = case trailRecent (trTrail t) of
            Just r | not (inNewLight news (reflectorsAt known (recentPose r)) lights) -> Just r{recentSince = now}
            _ -> Nothing

-- | What is kept, and told, of a frame the clip was made out in, in the
-- way and as the sighting given.
seenFrame :: Look -> Chosen -> Sighting -> Tracker -> (Tracker, Outcome, [Event])
seenFrame
    (Look now blobs shown from known)
    chosen@(Chosen way _ _ _)
    (Sighting seenPose fit sights unused hidden judged)
    t =
        ( t
            { trTrail = Trail (if wasLight then Nothing else Just recent) left
            , trSizes = sizes
            , trShowed = Just (presences sights, now)
            , trMadeOut = Just now
            , trCentre = asked
            , trLearners = learners
            , trStill = (trStill t){stillLights = lights}
            , trPending = []
            , trBlobs = roles (shownMask shown) [s | Just s <- toList sights] blobs
            }
        , Tracked
            (relativePose (appliedLevel applied) (appliedPivot applied) ref pose)
            (norm (poseT pose))
            fit
            seen
            judged
            chosen
        , [Corrected evidence | correcting]
            ++ requested
            ++ [Refined r (learnerCalibration (learnersPivot learnt)) | r <- refinements]
            ++ [ShapeEstimated est | Just est <- [shapeNews]]
            ++ calibrated
            ++ news
        )
        where
            k = knownCamera known
            m = knownClip known
            pivot = reachPivot (knownReach known)
            Carried believed since leaving = carryOn way now (centreBelief (trCentre t)) from
            -- If what was tracked for a moment was a light, and is learnt as
            -- one, it is no longer followed.
            confirmed = standing now since
            (lights, news) =
                learnSeen
                    now
                    (clipView k m confirmed seenPose sights (biggestAt sizes (centrePose (trCentre t))))
                    blobs
                    (trStill t)
            wasLight = confirmed == Unconfirmed && inNewLight news (reflectorsAt known seenPose) lights
            -- What was expected of the reflectors at the pose seen, and what was
            -- learnt of their sizes, as of this frame, before it.
            expected = expecting known now seenPose
            before = expectSizes expected
            clear = clarity before blobs seenPose sights
            Told pose centre fix evidence =
                tellApart k m pivot now clear seenPose sights (Centre (centrePose (trCentre t)) believed)
            correcting = fix /= MirrorNeither
            recent =
                Recent
                    pose
                    now
                    ( if showing expected sights == AllShowing
                        then now
                        else maybe now recentAllSeen (poseContinued way from)
                    )
                    since
            -- A reflector seen as a blob of its own teaches its size. One sharing
            -- a blob has its share guessed, not seen, so teaches nothing, as one
            -- unseen does.
            sizes =
                ( \size sight -> case sight of
                    Just s | sightKind s /= Merged -> learntFrom (metres pose) (sightPixels s) size
                    _ -> size
                )
                    <$> before
                    <*> sights
            ((asked, restarted), requested) =
                mapAccumL
                    (carryOut now pose)
                    (centre, if correcting then startOver (trLearners t) else trLearners t)
                    (trPending t)
            ref = fromMaybe pose (centrePose asked)
            -- What was believed of a pose left behind was believed of the centre
            -- too, so it isn't kept past a correction or a recentering.
            left
                | correcting || Recenter `elem` trPending t = Nothing
                | otherwise = leaving
            -- Only a pose surely the head's, its reflectors seen clearly, is
            -- learnt from.
            (learnt, refinements, shapeNews) = case clear of
                Clear | settled (centreBelief asked) -> learnFrom k now pivot pose restarted
                _ -> (lostSightOf restarted, [], Nothing)
            (learners, calibrated) = sweepOn now pose ref learnt
            applied = learnersPivot learners
            seen =
                Seen
                    [which | (which, Nothing) <- toList ((,) <$> reflectors <*> sights)]
                    (length [() | Just s <- toList sights, sightKind s == Merged])
                    unused
                    hidden

-- | Carry out a request at the given time, on a frame tracked at the
-- given pose: what it changes, and the event that says so.
carryOut :: Instant -> Pose -> (Centre, Learners) -> Request -> ((Centre, Learners), Event)
carryOut _ pose (centre, learners) Recenter = ((recenterOn pose centre, learners), Recentered)
carryOut now _ (centre, learners) Calibrate = ((centre, startSweep now learners), CalibrationStarted)
