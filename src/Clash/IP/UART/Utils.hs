module Clash.IP.UART.Utils
  ( baudTick,
    majority3,
    rxSynchronizer,
    sampleAndEvaluateAt,
    emptySample,
  )
where

import Clash.IP.UART.Types (UartConfig (..))
import Clash.Prelude

-- | Generate sixteen evenly-spaced sampling ticks per UART bit.
baudTick :: HiddenClockResetEnable dom => UartConfig -> Signal dom Bool
baudTick cfg = mealy tickStep 0 (pure ())
 where
  stepSize :: Unsigned 33
  stepSize = resize (baudRate cfg) * 16

  threshold :: Unsigned 33
  threshold = resize (clockFreq cfg)

  tickStep :: Unsigned 32 -> () -> (Unsigned 32, Bool)
  tickStep acc _
    | total >= threshold = (resize (total - threshold), True)
    | otherwise = (resize total, False)
   where
    total :: Unsigned 33
    total = resize acc + stepSize

-- | Two flip-flop synchronizer for an asynchronous UART input.
rxSynchronizer :: HiddenClockResetEnable dom => Signal dom Bit -> Signal dom Bit
rxSynchronizer rxInput = register 1 (register 1 rxInput)

sampleAndEvaluateAt ::
  Index 16 ->
  Index 16 ->
  Vec 3 Bit ->
  Bit ->
  (Index 16, Vec 3 Bit, Bit)
sampleAndEvaluateAt sampleStartCycle cycleIndex samples rxInput =
  (nextCycleIndex, updatedSamples, majority3 updatedSamples)
 where
  nextCycleIndex = cycleIndex + 1
  updatedSamples
    | cycleIndex == sampleStartCycle = replace (0 :: Index 3) rxInput samples
    | cycleIndex == sampleStartCycle + 1 = replace (1 :: Index 3) rxInput samples
    | cycleIndex == sampleStartCycle + 2 = replace (2 :: Index 3) rxInput samples
    | otherwise = samples

emptySample :: Vec 3 Bit
emptySample = repeat 0

majority3 :: Vec 3 Bit -> Bit
majority3 (firstBit :> secondBit :> thirdBit :> _) 
  | firstBit == secondBit = firstBit
  | otherwise = thirdBit
