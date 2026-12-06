{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Clash.IP.UART.Tx (UartTxReady (..), uartTx)
import Clash.IP.UART.Types
import Clash.Prelude
import qualified Prelude as P

main :: IO ()
main = P.mapM_ checkFrame
  [ (width, mode, stops, period)
  | width <- [1 .. 9]
  , mode <- [NoParity, EvenParity, OddParity, MarkParity, SpaceParity, IgnoreParity]
  , stops <- [OneStopBit, OneAndHalfStopBits, TwoStopBits]
  , period <- [1, 3]
  ]

checkFrame :: (Int, UartParity, UartStopBits, Int) -> IO ()
checkFrame (width, mode, stops, period) = do
  check "idle is ready and high" (P.take 1 samples) [(Ready, 1)]
  check "start lasts sixteen ticks (allowing initial tick phase)"
    (startLength >= 15 * period + 1 && startLength <= 16 * period) True
  check "data, parity, stop duration and busy flag" actual expected
 where
  cfg = UartConfig (fromIntegral (16 * period)) 1 (fromIntegral width) mode stops
  word = 0x1A5 :: BitVector 9
  -- A second request during transmission must be ignored.
  input = fromList (P.replicate 4 Nothing P.++ [Just word]
    P.++ P.replicate 20 Nothing P.++ [Just 0] P.++ P.repeat Nothing)
  samples = sampleN @System 800 (bundle (uartTx cfg input))
  busy = P.dropWhile ((== Ready) . fst) samples
  startLength = P.length (P.takeWhile ((== 0) . snd) (P.take (16 * period) busy))
  -- The first data bit is one, so its edge identifies the end of the start bit.
  actual = P.take (P.length expected) (P.drop startLength busy)
  bits = P.map (\i -> if testBit word i then 1 else 0) [0 .. width - 1]
  xorBit = P.foldl (/=) False (P.map (== 1) bits)
  parityBits = case mode of
    NoParity -> []
    EvenParity -> [if xorBit then 1 else 0]
    OddParity -> [if xorBit then 0 else 1]
    MarkParity -> [1]
    _ -> [0]
  stopTicks = case stops of
    OneStopBit -> 16
    OneAndHalfStopBits -> 24
    TwoStopBits -> 32
  expected = P.map (\b -> (NotReady, b))
    (P.concatMap (P.replicate (16 * period)) (bits P.++ parityBits)
      P.++ P.replicate (stopTicks * period) 1)
    P.++ P.replicate 4 (Ready, 1)
  check label actualValue expectedValue
    | actualValue == expectedValue = pure ()
    | otherwise = P.error (show (width, mode, stops, period) P.++ ": " P.++ label
        P.++ "\nexpected: " P.++ show expectedValue P.++ "\nactual: " P.++ show actualValue)
