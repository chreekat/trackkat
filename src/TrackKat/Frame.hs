-- | Decoding the camera's data stream into blobs.
--
-- The camera thresholds each image itself and sends only "stripes": runs of
-- bright pixels on one scan line, with their brightness sums. We join
-- touching stripes into blobs and take brightness-weighted centroids.
--
-- Packet layout ported from linuxtrack's @tir_img.c@ (MIT licence).
module TrackKat.Frame
    ( Stripe (..)
    , Packet (..)
    , Blob (..)
    , blobAxes
    , blobElongation
    , parseStream
    , decodeStripe
    , encodeStripe
    , stripesToBlobs
    , joined
    , frameWidth
    , frameHeight
    )
where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.List (partition, sortOn)
import Data.Maybe (isJust)
import Data.Ord (Down (..))
import Data.Word (Word8)

-- | The camera's image, in pixels.
frameWidth, frameHeight :: Int
frameWidth = 640
frameHeight = 480

-- | A run of bright pixels on one scan line.
data Stripe = Stripe
    { stLine :: !Int
    , stStart :: !Int
    , stPoints :: !Int
    , stSumX :: !Int
      -- ^ sum of brightness * (x - start)
    , stSum :: !Int
      -- ^ sum of brightness
    }
    deriving (Eq, Show)

stStop :: Stripe -> Int
stStop s = stStart s + stPoints s - 1

-- | One thing the camera sent. See Note [Camera byte stream].
data Packet
    = -- | frame counter, stripes
      Frame !Word8 [Stripe]
    | StatusReply B.ByteString
    | DevInfoReply B.ByteString
    | Unknown B.ByteString
    | Corrupt String B.ByteString
    deriving (Show)

-- | Cut as many complete packets as possible off the front of the camera's
-- byte stream, returning them and the incomplete remainder to prepend to the
-- next transfer. See Note [Camera byte stream].
parseStream :: B.ByteString -> ([Packet], B.ByteString)
parseStream bs
    | B.length bs < 4 = ([], bs)
    | isFrameHeader bs = case frameEnd bs of
        Complete n -> emit (parseFrame (B.take n bs)) (B.drop n bs)
        Incomplete
            | B.length bs > maxFrameBytes -> resync "frame too long"
            | otherwise -> ([], bs)
        Interrupted -> resync "frame interrupted by the next one"
    | otherwise = case replyStart bs of
        Just (n, t) -> if n > B.length bs then ([], bs) else emit (reply t (B.take n bs)) (B.drop n bs)
        Nothing -> resync "unrecognized bytes"
    where
        emit p rest = let (ps, r) = parseStream rest in (p : ps, r)
        resync why = case findFrameHeader 1 (const True) bs of
            Just j -> emit (Corrupt why (B.take j bs)) (B.drop j bs)
            -- Keep a tail that could be the start of a header.
            Nothing -> ([Corrupt why (B.dropEnd 3 bs)], B.takeEnd 3 bs)
        reply t = case t of
            0x20 -> StatusReply
            0x40 -> DevInfoReply
            _ -> Unknown

-- Note [Camera byte stream]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The camera's output is a byte stream that USB delivers in arbitrary
-- chunks: one transfer can hold several packets, and a packet can be split
-- across transfers. Replies to commands start with their length and a type
-- byte. Frames have no length up front: a 4-byte header (counter, 0x10,
-- stripe format, check byte; the four XOR to 0xAA), the stripes, and then a
-- big-endian 32-bit count of stripe bytes. So a frame ends at the first
-- stripe boundary where that count matches, followed by the end of the data
-- or the next packet. If the next frame's header turns up first, the frame
-- lost its tail and is reported corrupt.

-- | The length and type of the reply to a command that the stream starts
-- with, if it starts with one.
replyStart :: B.ByteString -> Maybe (Int, Word8)
replyStart b
    | B.length b >= 2 && t `elem` [0x10, 0x20, 0x40, 0x1C] && n > 0 = Just (n, t)
    | otherwise = Nothing
    where
        n = fromIntegral (B.index b 0)
        t = B.index b 1

maxFrameBytes :: Int
maxFrameBytes = 65536

data FrameEnd = Complete Int | Incomplete | Interrupted

isFrameHeader :: B.ByteString -> Bool
isFrameHeader b =
    B.length b >= 4
        && B.index b 1 == 0x10
        && B.index b 2 `elem` [0, 5]
        && foldl' xor 0 (B.unpack (B.take 4 b)) == 0xAA

-- | Offset of the first frame header at or after the given offset whose
-- counter satisfies the predicate.
findFrameHeader :: Int -> (Word8 -> Bool) -> B.ByteString -> Maybe Int
findFrameHeader from ok b =
    case filter (\j -> let h = B.drop j b in isFrameHeader h && ok (B.index h 0)) [from .. B.length b - 4] of
        j : _ -> Just j
        [] -> Nothing

-- | Where the frame at the start of the stream ends.
frameEnd :: B.ByteString -> FrameEnd
frameEnd b = go 4
    where
        stripeBytes = if B.index b 2 == 5 then 8 else 4
        successor = findFrameHeader 4 (== B.index b 0 + 1) b
        limit = maybe (B.length b) id successor
        go k
            | k + 4 > limit = maybe Incomplete (const Interrupted) successor
            | be32 (B.drop k b) == k - 4 =
                let rest = B.drop (k + 4) b
                 in if B.null rest || isFrameHeader rest || isJust (replyStart rest)
                        then Complete (k + 4)
                        else if B.length rest < 4 then Incomplete else go (k + stripeBytes)
            | otherwise = go (k + stripeBytes)

be32 :: B.ByteString -> Int
be32 = foldl' (\acc w -> acc `shiftL` 8 .|. fromIntegral w) 0 . B.unpack . B.take 4

-- | Decode one complete frame. See Note [Camera byte stream].
parseFrame :: B.ByteString -> Packet
parseFrame bs
    | len < 8 = Corrupt "short frame" bs
    | foldl' xor 0 (B.unpack (B.take 4 bs)) /= 0xAA = Corrupt "bad header checksum" bs
    | trailer /= len - 8 = Corrupt ("bad length " ++ show trailer ++ " /= " ++ show (len - 8)) bs
    | otherwise = Frame (B.index bs 0) (stripes (B.take (len - 8) (B.drop 4 bs)))
    where
        len = B.length bs
        trailer = be32 (B.drop (len - 4) bs)
        stripeSize = if B.index bs 2 == 5 then 8 else 4
        decode = if stripeSize == 8 then decodeStripe else decodeShortStripe
        stripes p
            | B.length p < stripeSize = []
            | otherwise = decode (B.take stripeSize p) : stripes (B.drop stripeSize p)

-- | The 8-byte TrackIR 5 stripe: start(10) line(9) points(10) sumX(20) sum(15).
decodeStripe :: B.ByteString -> Stripe
decodeStripe p =
    Stripe
        { stStart = b 0 `shiftL` 2 .|. b 1 `shiftR` 6
        , stLine = (b 1 .&. 0x3F) `shiftL` 3 .|. b 2 `shiftR` 5
        , stPoints = (b 2 .&. 0x1F) `shiftL` 5 .|. b 3 `shiftR` 3
        , stSumX = (b 3 .&. 7) `shiftL` 17 .|. b 4 `shiftL` 9 .|. b 5 `shiftL` 1 .|. b 6 `shiftR` 7
        , stSum = (b 6 .&. 0x7F) `shiftL` 8 .|. b 7
        }
    where
        b i = fromIntegral (B.index p i) :: Int

-- | Inverse of 'decodeStripe', for tests and simulation.
encodeStripe :: Stripe -> B.ByteString
encodeStripe (Stripe line start points sumX s) =
    B.pack $
        map
            fromIntegral
            [ start `shiftR` 2
            , (start .&. 3) `shiftL` 6 .|. line `shiftR` 3
            , (line .&. 7) `shiftL` 5 .|. points `shiftR` 5
            , (points .&. 0x1F) `shiftL` 3 .|. sumX `shiftR` 17
            , (sumX `shiftR` 9) .&. 0xFF
            , (sumX `shiftR` 1) .&. 0xFF
            , (sumX .&. 1) `shiftL` 7 .|. s `shiftR` 8
            , s .&. 0xFF
            ]

-- | Older 4-byte stripe without brightness; every pixel counts as 1.
decodeShortStripe :: B.ByteString -> Stripe
decodeShortStripe p =
    Stripe
        { stLine = b 0 .|. bit 0x20 0x100
        , stStart = b 1 .|. bit 0x80 0x100 .|. bit 0x10 0x200
        , stPoints = n
        , stSumX = n * (n - 1) `div` 2
        , stSum = n
        }
    where
        b i = fromIntegral (B.index p i) :: Int
        bit m v = if b 3 .&. m /= 0 then v else 0
        stop = b 2 .|. bit 0x40 0x100 .|. bit 0x08 0x200
        n = stop - (b 1 .|. bit 0x80 0x100 .|. bit 0x10 0x200) + 1

-- | Stripes that touch, taken as one bright thing in the image.
data Blob = Blob
    { blobX :: !Double
    , blobY :: !Double
      -- ^ brightness-weighted centroid
    , blobPoints :: !Int
    , blobWeight :: !Int
    , blobVarX :: !Double
      -- ^ variance of the lit pixels' x, in pixels squared
    , blobVarY :: !Double
    , blobCovXY :: !Double
    }
    deriving (Eq, Show)

-- | A blob's spread along its longest and shortest axes (variances, in
-- pixels squared), and the direction of the longest axis in radians from
-- the image's x axis toward its y axis.
blobAxes :: Blob -> (Double, Double, Double)
blobAxes b = (mid + half, max 0 (mid - half), 0.5 * atan2 (2 * blobCovXY b) (blobVarX b - blobVarY b))
    where
        mid = (blobVarX b + blobVarY b) / 2
        half = sqrt (((blobVarX b - blobVarY b) / 2) ^ (2 :: Int) + blobCovXY b ^ (2 :: Int))

-- | How much longer a blob is than it is wide: 1 for a round one.
blobElongation :: Blob -> Double
blobElongation b = let (major, minor, _) = blobAxes b in sqrt (major / max minor (1 / 12))

-- | Join stripes that touch (adjacent lines, overlapping columns) into blobs,
-- keep those with between @minPts@ and @maxPts@ pixels, heaviest first.
stripesToBlobs :: Int -> Int -> [Stripe] -> [Blob]
stripesToBlobs minPts maxPts =
    sortOn (Down . blobWeight)
        . filter (\b -> blobPoints b >= minPts && blobPoints b <= maxPts)
        . map toBlob
        . joined
        . sortOn stLine

-- | Stripes, in order of their lines, joined where they touch: the groups
-- latest joined first, each the stripe that joined it last and then the
-- groups that stripe joined, in their order.
joined :: [Stripe] -> [[Stripe]]
joined = finish . foldl' add ([], [])
    where
        -- The groups a stripe to come may touch, latest joined first, and
        -- after them, in the same order, those none can. A stripe touches only
        -- groups that reach the line before its own, which are the first.
        add (reaching, past) s =
            let (near, far) = span (\g -> groupLine g >= stLine s - 1) reaching
                (touching, rest) = partition (any (touches s) . groupEdge) near
                edge = s : [t | g <- touching, t <- groupEdge g, stLine t >= stLine s - 1]
             in (Group (stLine s) edge (Joined s (map groupStripes touching)) : rest, far ++ past)
        touches s t =
            abs (stLine s - stLine t) <= 1
                && stStart s <= stStop t
                && stStart t <= stStop s
        finish (reaching, past) = map (\g -> flatten (groupStripes g) []) (reaching ++ past)
        flatten (Joined s gs) rest = s : foldr flatten rest gs

-- | Stripes joined so far, as 'joined' keeps them.
data Group = Group
    { groupLine :: !Int
      -- ^ the line of its last stripe
    , groupEdge :: [Stripe]
      -- ^ its stripes on that line and the one before
    , groupStripes :: Joined
    }

-- | A stripe, and the stripes it joined, in order.
data Joined = Joined Stripe [Joined]

toBlob :: [Stripe] -> Blob
toBlob ss
    | w > 0 =
        Blob
            (sumOf (\s -> fromIntegral (stSum s * stStart s + stSumX s)) / w')
            (sumOf (\s -> fromIntegral (stSum s * stLine s)) / w')
            pts
            w
            varX
            varY
            covXY
    | otherwise =
        Blob meanX meanY pts 0 varX varY covXY
    where
        sumOf f = sum (map f ss) :: Double
        w = sum (map stSum ss)
        w' = fromIntegral w
        pts = sum (map stPoints ss)
        p' = fromIntegral pts
        -- Moments of the lit pixels, each counted once: a stripe's pixels are
        -- at x = start .. start + n - 1 on its line.
        count s = fromIntegral (stPoints s)
        first s = fromIntegral (stStart s)
        line s = fromIntegral (stLine s)
        xs s = let n = count s in n * first s + n * (n - 1) / 2
        xxs s = let n = count s; a = first s in n * a * a + a * n * (n - 1) + (n - 1) * n * (2 * n - 1) / 6
        meanX = sumOf xs / p'
        meanY = sumOf (\s -> count s * line s) / p'
        varX = sumOf xxs / p' - meanX * meanX
        varY = sumOf (\s -> count s * line s * line s) / p' - meanY * meanY
        covXY = sumOf (\s -> line s * xs s) / p' - meanX * meanY
