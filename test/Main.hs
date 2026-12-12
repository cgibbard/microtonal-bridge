module Main (main) where

import Bridge
import Control.Monad (unless)
import Data.Bits (shiftR, (.&.))
import System.Exit (exitFailure)

-- | What a freshly configured state machine answers to each message.
run :: Tuning -> [Msg] -> IO [[Msg]]
run tuning msgs = configure tuning >> mapM step msgs

on, off, bend :: Int -> Int -> Msg
on c k = Msg (0x90 + c) k 100
off c k = Msg (0x80 + c) k 0
bend c v = Msg (0xE0 + c) (v .&. 0x7F) (v `shiftR` 7)

main :: IO ()
main = do
  edo31 <- either error id . parseScl <$> readFile "scales/31edo.scl"
  let middleC = 440 * 2 ** (-0.75)
      t31 = mkTuning edo31 60 middleC 48
      t12 = mkTuning (edo 12) 60 middleC 2
      full = [on 0 k | k <- [40 .. 54]]
      gives action expected = (== expected) <$> action
  results <-
    traverse
      sequenceA
      [ ("scl ratios, cents and comments", pure (parseScl "! c\r\n\r\n 3\n!\n 3/2 fifth\n 700.\n2\n" == Right [1200 * logBase 2 1.5, 700, 1200]))
      , ("scl too short", pure (parseScl "x\n3\n2/1\n" == Left "expected a description, a note count of at least 1 and that many pitches"))
      , ("scl bad pitch", pure (parseScl "x\n1\n-2/1\n" == Left "bad pitch: -2/1"))
      , ("31edo.scl is edo 31", pure (length edo31 == 31 && and (zipWith (\a b -> abs (a - b) < 1e-5) edo31 (edo 31))))
      , ("1/1", run t31 [on 0 60] `gives` [[bend 1 8192, on 1 60]])
      , ("one 31edo step is 38.7 cents", run t31 [on 0 61] `gives` [[bend 1 8258, on 1 60]])
      , ("31 steps are an octave", run t31 [on 0 91] `gives` [[bend 1 8192, on 1 72]])
      , ("channel 2 is an octave up", run t31 [on 1 60] `gives` [[bend 1 8192, on 1 72]])
      , ("channel 16 is an octave down", run t31 [on 15 60] `gives` [[bend 1 8192, on 1 48]])
      , ("channel 9 is out of range", run t31 [on 8 60] `gives` [[]])
      , ("12edo is unbent", run t12 [on 0 61] `gives` [[bend 1 8192, on 1 61]])
      , ("bend range", (`elem` [[[bend 1 10240, on 1 60]], [[bend 1 6144, on 1 61]]]) <$> run (mkTuning [50, 1200] 60 middleC 2) [on 0 61])
      , ("root key and frequency", run (mkTuning edo31 69 440 48) [on 0 69] `gives` [[bend 1 8192, on 1 69]])
      ,
        ( "least recently used channel"
        , run t12 [on 0 60, off 0 60, on 0 62, on 0 64, off 0 64, off 0 62, on 0 65]
            `gives` [[bend 1 8192, on 1 60], [off 1 60], [bend 2 8192, on 2 62], [bend 3 8192, on 3 64], [off 3 64], [off 2 62], [bend 4 8192, on 4 65]]
        )
      ,
        ( "channels come back oldest release first"
        , (drop 17 <$> run t12 (full ++ [off 0 41, off 0 40, on 0 60, on 0 61]))
            `gives` [[bend 2 8192, on 2 60], [bend 1 8192, on 1 61]]
        )
      ,
        ( "sixteenth note steals the oldest"
        , (drop 15 <$> run t12 (full ++ [on 0 60, off 0 40, off 0 60]))
            `gives` [[Msg 0x81 40 64, bend 1 8192, on 1 60], [], [off 1 60]]
        )
      , ("retrigger", (drop 1 <$> run t12 [on 0 60, on 0 60]) `gives` [[Msg 0x81 60 64, bend 2 8192, on 2 60]])
      , ("note on with velocity 0", (drop 1 <$> run t12 [on 0 60, Msg 0x90 60 0]) `gives` [[Msg 0x81 60 64]])
      , ("poly pressure", (drop 2 <$> run t12 [on 0 60, on 1 60, Msg 0xA1 60 9]) `gives` [[Msg 0xD2 9 0]])
      , ("the rest goes to the master channel", run t12 [Msg 0xB5 64 127, Msg 0xE3 1 2] `gives` [[Msg 0xB0 64 127], [Msg 0xE0 1 2]])
      , ("all notes off", (drop 2 <$> run t12 [on 0 60, on 0 62, Msg 0xB0 123 0, on 0 64]) `gives` [[off 1 60, off 2 62, Msg 0xB0 123 0], [bend 3 8192, on 3 64]])
      , ("mpe init", pure (take 5 (mpeInit 48) == [Msg 0xB0 101 0, Msg 0xB0 100 6, Msg 0xB0 6 15, Msg 0xB0 101 127, Msg 0xB0 100 127] && Msg 0xBF 6 48 `elem` mpeInit 48))
      ]
  let failures = [name | (name, False) <- results]
  unless (null failures) (mapM_ (putStrLn . ("FAIL: " ++)) failures >> exitFailure)
