{-# LANGUAGE InterruptibleFFI #-}

module Main (main) where

import Bridge
import Control.Exception (finally)
import Control.Monad (foldM, mfilter, when)
import Data.Foldable (for_)
import Data.Word (Word32)
import Foreign (Ptr, withArrayLen)
import Foreign.C (CInt (..), CString, Errno (..), eINTR, errnoToIOError, withCString)
import System.Console.GetOpt (ArgDescr (NoArg, ReqArg), ArgOrder (Permute), OptDescr (Option), getOpt, usageInfo)
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)
import System.IO (IOMode (ReadMode), hGetContents, hPutStrLn, openBinaryFile, stderr)
import Text.Read (readMaybe)

foreign import ccall unsafe "mb_open" c_open :: IO CInt

foreign import ccall unsafe "mb_list" c_list :: IO ()

foreign import ccall unsafe "mb_connect" c_connect :: CString -> IO CInt

-- interruptible: Ctrl-C makes the blocking read in there fail with EINTR, and
-- the runtime raises the interrupt once the call has returned.
-- shortcut: an interrupt landing in the microsecond an event is being
-- translated only takes effect on the next event or Ctrl-C; block signals
-- around ppoll in mb_run if that ever matters.
foreign import ccall interruptible "mb_run" c_run :: Ptr Word32 -> CInt -> IO CInt

foreign import ccall unsafe "mb_close" c_close :: IO ()

data Opts = Opts
  { edoSteps :: Maybe Int
  , rootKey :: Int
  , rootFreq :: Double
  , octaves :: Int
  , bendRange :: Int
  , device :: Maybe String
  , list :: Bool
  }

defaults :: Opts
defaults = Opts Nothing 0 (440 * 2 ** (-0.75)) (-2) 48 Nothing False

options :: [OptDescr (Opts -> Either String Opts)]
options =
  [ Option "e" ["edo"] (arg "number of steps" (>= 1) (\v o -> o{edoSteps = Just v}) "N")
      "divide the octave into N equal steps instead of reading a scale"
  , Option "k" ["root-key"] (arg "root key" (\v -> v >= 0 && v <= 127) (\v o -> o{rootKey = v}) "KEY")
      "key that plays the scale's 1/1 (default 0)"
  , Option "f" ["root-freq"] (arg "root frequency" (> 0) (\v o -> o{rootFreq = v}) "HZ")
      "frequency of that 1/1 (default 261.63, middle C)"
  , Option "o" ["octaves"] (arg "octave shift" (\v -> abs v <= 16) (\v o -> o{octaves = v}) "N")
      "shift everything by N periods (default -2: the 1/1 is on channel 3)"
  , Option "b" ["bend-range"] (arg "bend range" (\v -> v >= 1 && v <= 96) (\v o -> o{bendRange = v}) "SEMITONES")
      "pitch bend range of the synth's MPE member channels (default 48)"
  , Option "d" ["device"] (ReqArg (\s o -> Right o{device = Just s}) "NAME")
      "take input from the first MIDI device whose name contains NAME"
  , Option "l" ["list"] (NoArg (\o -> Right o{list = True}))
      "list the MIDI devices --device can pick, then exit"
  ]
  where
    arg what ok set = ReqArg $ \s o ->
      maybe (Left ("invalid " ++ what ++ ": " ++ s ++ "\n")) (Right . (`set` o)) (mfilter ok (readMaybe s))

usage :: String
usage =
  usageInfo
    "usage: microtonal-bridge [OPTION...] (SCALE.scl | --edo N)\n\n\
    \Input channels 1-8 play 0 to +7 periods of the scale above channel 1,\n\
    \channels 9-16 play -8 to -1. Output is MPE: master channel 1, notes on 2-16.\n"
    options

main :: IO ()
main = do
  (setters, files, errors) <- getOpt Permute options <$> getArgs
  opts <- case (foldM (flip ($)) defaults setters, errors) of
    (Right o, []) -> pure o
    (o, _) -> die (concat errors ++ either id (const "") o ++ usage)
  let open = alsa "opening the ALSA sequencer" =<< c_open
  when (list opts) (open >> c_list >> exitSuccess)
  scale <- case (edoSteps opts, files) of
    (Just n, []) -> pure (edo n)
    -- binary: .scl descriptions are often Latin-1, which must not fail to decode
    (Nothing, [path]) -> either (die . ((path ++ ": ") ++)) pure . parseScl =<< hGetContents =<< openBinaryFile path ReadMode
    _ -> die usage
  -- shifting by whole periods is the same as moving the 1/1
  let root = rootFreq opts * 2 ** (fromIntegral (octaves opts) * last scale / 1200)
  configure (mkTuning scale (rootKey opts) root (bendRange opts))
  open
  for_ (device opts) $ \name ->
    alsa ("finding a MIDI device named like " ++ show name ++ " (--list shows them)") =<< withCString name c_connect
  hPutStrLn stderr ("MicrotonalBridge: " ++ show (length scale) ++ " notes per period; synths see the MIDI input \"MicrotonalBridge out\"")
  withArrayLen (map pack (mpeInit (bendRange opts))) $ \n initMsgs ->
    let run = do
          r <- c_run initMsgs (fromIntegral n)
          -- a signal that was not an interrupt (say SIGCONT): carry on
          if Errno (-r) == eINTR then run else alsa "reading MIDI input" r
     in run `finally` c_close

alsa :: String -> CInt -> IO ()
alsa what r = when (r < 0) (ioError (errnoToIOError what (Errno (-r)) Nothing Nothing))
