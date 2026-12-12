-- | Configuration of the C state machine in cbits/bridge.c: Scala scale
-- parsing, the tuning table and the MPE setup messages.
module Bridge (Msg (..), pack, parseScl, edo, Tuning, mkTuning, mpeInit, configure, step) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (isDigit)
import Data.Int (Int32)
import Data.Maybe (listToMaybe)
import Data.Word (Word32)
import Foreign (Ptr, allocaArray, peekArray, withArray)
import Foreign.C (CInt (..))
import Text.Read (readMaybe)

foreign import ccall unsafe "mb_configure" c_configure :: Ptr Int32 -> IO ()

foreign import ccall unsafe "mb_step" c_step :: Word32 -> Ptr Word32 -> IO CInt

-- | A channel voice message as on the wire: status byte and two data bytes.
data Msg = Msg !Int !Int !Int deriving (Eq, Show)

-- | The form messages cross to C in: status << 16 | data1 << 8 | data2.
pack :: Msg -> Word32
pack (Msg status d1 d2) = fromIntegral (status `shiftL` 16 .|. d1 `shiftL` 8 .|. d2)

-- | The pitches of a Scala .scl file in cents above the implicit 1/1; the last
-- one is the period.
parseScl :: String -> Either String [Double]
parseScl s = case filter ((/= "!") . take 1) (lines (filter (/= '\r') s)) of
  _description : count : rest
    | Just n <- readMaybe =<< listToMaybe (words count)
    , n >= 1
    , length rest >= n ->
        traverse pitch (take n rest)
  _ -> Left "expected a description, a note count of at least 1 and that many pitches"
  where
    pitch l = maybe (Left ("bad pitch: " ++ l)) Right (cents =<< listToMaybe (words l))
    cents w = case (break (== '.') w, break (== '/') w) of
      -- Scala allows "100." and ".5", which `read` does not
      ((i, _ : f), _) -> readMaybe ((if any isDigit i then i else i ++ "0") ++ "." ++ f ++ "0")
      (_, (a, _ : b)) -> ratio a b
      _ -> ratio w "1"
    ratio a b = case (readMaybe a, readMaybe b) of
      (Just x, Just y) | x > 0, y > 0 -> Just (1200 * logBase 2 (fromInteger x / fromInteger y))
      _ -> Nothing

-- | The scale that divides the octave into n equal steps.
edo :: Int -> [Double]
edo n = [1200 * fromIntegral i / fromIntegral n | i <- [1 .. n]]

-- | Output key and 14-bit pitch bend for each of the 2048 inputs
-- (channel * 128 + key), as key * 16384 + bend; -1 where the pitch is outside
-- the MIDI range.
newtype Tuning = Tuning [Int32]

-- | The input channel is a signed 4-bit octave (period) offset, as in Surge XT:
-- channels 1-8 shift by 0 to +7 periods, channels 9-16 by -8 to -1.
mkTuning :: [Double] -> Int -> Double -> Int -> Tuning
mkTuning scale rootKey rootFreq bendRange =
  Tuning
    [ if key < 0 || key > 127 then -1 else fromIntegral (key * 16384 + bend)
    | channel <- [0 .. 15]
    , k <- [0 .. 127]
    , let (periods, degree) = (k - rootKey + n * if channel > 7 then channel - 16 else channel) `divMod` n
          pitch = root + (fromIntegral periods * last scale + (0 : scale) !! degree) / 100
          key = round pitch :: Int
          offset = round ((pitch - fromIntegral key) * 8192 / fromIntegral bendRange)
          bend = max 0 (min 16383 (8192 + offset))
    ]
  where
    n = length scale
    root = 69 + 12 * logBase 2 (rootFreq / 440)

-- | MPE Configuration Message for a 15-channel lower zone, then the pitch bend
-- range in semitones on every member channel.
mpeInit :: Int -> [Msg]
mpeInit bendRange = rpn 0 6 [(6, 15)] ++ concat [rpn c 0 [(6, bendRange), (38, 0)] | c <- [1 .. 15]]
  where
    -- deselects the parameter afterwards so later data entry cannot change it
    rpn c n values = [Msg (0xB0 .|. c) cc v | (cc, v) <- [(101, 0), (100, n)] ++ values ++ [(101, 127), (100, 127)]]

-- | Loads the tuning into the state machine and silences it.
configure :: Tuning -> IO ()
configure (Tuning table) = withArray table c_configure

-- | Runs one message through the state machine. The bridge does this in C,
-- this is for the tests.
step :: Msg -> IO [Msg]
step msg = allocaArray 16 $ \out -> do
  n <- c_step (pack msg) out
  map unpack <$> peekArray (fromIntegral n) out
  where
    unpack w = let m = fromIntegral w in Msg (m `shiftR` 16) (m `shiftR` 8 .&. 0x7F) (m .&. 0x7F)
