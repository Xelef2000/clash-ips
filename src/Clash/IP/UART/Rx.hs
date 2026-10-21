module Clash.IP.UART.Rx
  ( uartRx,
  )
where

import Clash.IP.UART.Types
import Clash.IP.UART.Utils
import Clash.Prelude

-- | Configurable UART receiver. A completed, parity-checked frame produces
-- 'Just' the received word for one clock cycle; framing/parity errors produce
-- no output. The returned word is nine bits wide for 5- to 9-bit UART modes.
uartRx ::
  HiddenClockResetEnable dom =>
  UartConfig ->
  Signal dom Bit ->
  Signal dom (Maybe (BitVector 9))
uartRx cfg rx = mealy gatedStep IdleLow (bundle (baudTick cfg, rxSynchronizer rx))
 where
  gatedStep state (tick, rxBit)
    | tick = rxStep cfg state rxBit
    | otherwise = (state, Nothing)

data RxState
  = IdleLow
  | IdleHigh
  | Start (Index 16) (Vec 3 Bit)
  | Data (Index 16) (Vec 3 Bit) (Index 9) (BitVector 9)
  | ParityEval (Index 16) (Vec 3 Bit) (BitVector 9)
  | StopOne (Index 16) (Vec 3 Bit) (BitVector 9)
  | StopTwo (Index 16) (Vec 3 Bit) (BitVector 9)
  deriving (Generic, NFDataX)

rxStep :: UartConfig -> RxState -> Bit -> (RxState, Maybe (BitVector 9))
rxStep _ IdleLow rxInput
  | rxInput == 1 = (IdleHigh, Nothing)
  | otherwise = (IdleLow, Nothing)
rxStep _ IdleHigh rxInput
  | rxInput == 0 = (Start 0 emptySample, Nothing)
  | otherwise = (IdleHigh, Nothing)
rxStep _ (Start cycleIndex samples) rxInput
  | cycleIndex == 14 = finishBit
  | otherwise = (Start nextCycleIndex updatedSamples, Nothing)
 where
  (nextCycleIndex, updatedSamples, sampledBit) = sampleAndEvaluateAt 6 cycleIndex samples rxInput
  finishBit
    | sampledBit == 0 = (Data 0 emptySample 0 0, Nothing)
    | otherwise = (IdleLow, Nothing)
rxStep config (Data cycleIndex samples bitIndex dataWord) rxInput
  | cycleIndex == 15 && fromIntegral (bitIndex + 1) == dataBits config = finishBit
  | cycleIndex == 15 = (Data 0 emptySample (bitIndex + 1) updatedDataWord, Nothing)
  | otherwise = (Data nextCycleIndex updatedSamples bitIndex dataWord, Nothing)
 where
  updatedDataWord = replaceBit bitIndex sampledBit dataWord
  (nextCycleIndex, updatedSamples, sampledBit) = sampleAndEvaluateAt 7 cycleIndex samples rxInput
  finishBit
    | parity config == NoParity = (StopOne 0 emptySample updatedDataWord, Nothing)
    | otherwise = (ParityEval 0 emptySample updatedDataWord, Nothing)
rxStep config (ParityEval cycleIndex samples dataWord) rxInput
  | cycleIndex == 15 = finishBit
  | otherwise = (ParityEval nextCycleIndex updatedSamples dataWord, Nothing)
 where
  (nextCycleIndex, updatedSamples, sampledBit) = sampleAndEvaluateAt 7 cycleIndex samples rxInput
  expectedParity
    | parity config == EvenParity = reduceXor dataWord
    | parity config == OddParity = complement (reduceXor dataWord)
    | parity config == MarkParity = 1
    | parity config == SpaceParity = 0
    | otherwise = sampledBit
  finishBit
    | sampledBit == expectedParity = (StopOne 0 emptySample dataWord, Nothing)
    | otherwise = (IdleLow, Nothing)
rxStep config (StopOne cycleIndex samples dataWord) rxInput
  | cycleIndex == 15 = finishBit
  | otherwise = (StopOne nextCycleIndex updatedSamples dataWord, Nothing)
 where
  (nextCycleIndex, updatedSamples, sampledBit) = sampleAndEvaluateAt 7 cycleIndex samples rxInput
  finishBit
    | sampledBit == 1 && stopBits config == OneStopBit = (IdleHigh, Just dataWord)
    | sampledBit == 1 = (StopTwo 0 emptySample dataWord, Nothing)
    | otherwise = (IdleLow, Nothing)
rxStep config (StopTwo cycleIndex samples dataWord) rxInput
  | cycleIndex == evaluationCycle = finishBit
  | otherwise = (StopTwo nextCycleIndex updatedSamples dataWord, Nothing)
 where
  (sampleStartCycle, evaluationCycle)
    | stopBits config == OneAndHalfStopBits = (3, 7)
    | otherwise = (7, 15)
  (nextCycleIndex, updatedSamples, sampledBit) = sampleAndEvaluateAt sampleStartCycle cycleIndex samples rxInput
  finishBit
    | sampledBit == 1 = (IdleHigh, Just dataWord)
    | otherwise = (IdleLow, Nothing)
