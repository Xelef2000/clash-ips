module Clash.IP.UART.Tx
  ( uartTx,
    UartTxReady (..),
  )
where

import Clash.IP.UART.Types
import Clash.IP.UART.Utils
import Clash.Prelude

data UartTxReady = Ready | NotReady
  deriving (Show, Eq, Generic, NFDataX)

-- | Configurable Moore-machine UART transmitter. A word is accepted when the
-- input is 'Just' and the ready output is 'Ready'. Inputs while busy are ignored.
-- Only the configured low data bits are sent, least-significant bit first.
-- 'IgnoreParity' sends a space (zero) parity bit.
uartTx ::
  HiddenClockResetEnable dom =>
  UartConfig ->
  Signal dom (Maybe (BitVector 9)) ->
  (Signal dom UartTxReady, Signal dom Bit)
uartTx cfg dat =
  unbundle $
    moore nextState (txOutput cfg) Idle (bundle (baudTick cfg, dat))
 where
  nextState Idle (_, Just d) = txStep cfg Idle d
  nextState Idle _ = Idle
  nextState s (True, _) = txStep cfg s 0
  nextState s _ = s

data TxState
  = Idle
  | Start (Index 16) (BitVector 9)
  | Data (Index 16) (Index 9) (BitVector 9)
  | ParitySend (Index 16) (BitVector 9)
  | StopOne (Index 16) (BitVector 9)
  | StopTwo (Index 16) (BitVector 9)
  deriving (Generic, NFDataX, Eq)

txStep :: UartConfig -> TxState -> BitVector 9 -> TxState
txStep config Idle dataWord = Start 0 maskedDataWord
 where
  maskedDataWord = dataWord .&. ((1 `shiftL` fromIntegral (dataBits config)) - 1)
txStep _ (Start cycleIndex dataWord) _
  | cycleIndex == 15 = Data 0 0 dataWord
  | otherwise = Start (cycleIndex + 1) dataWord
txStep config (Data cycleIndex bitIndex dataWord) _
  | cycleIndex == 15 && fromIntegral bitIndex == dataBits config - 1 = finishBit
  | cycleIndex == 15 = Data 0 (bitIndex + 1) dataWord
  | otherwise = Data (cycleIndex + 1) bitIndex dataWord
 where
  finishBit
    | parity config == NoParity = StopOne 0 dataWord
    | otherwise = ParitySend 0 dataWord
txStep _ (ParitySend cycleIndex dataWord) _
  | cycleIndex == 15 = StopOne 0 dataWord
  | otherwise = ParitySend (cycleIndex + 1) dataWord
txStep config (StopOne cycleIndex dataWord) _
  | cycleIndex == 15 = finishBit
  | otherwise = StopOne (cycleIndex + 1) dataWord
 where
  finishBit
    | stopBits config == OneStopBit = Idle
    | otherwise = StopTwo 0 dataWord
txStep config (StopTwo cycleIndex dataWord) _
  | cycleIndex == evaluationCycle = Idle
  | otherwise = StopTwo (cycleIndex + 1) dataWord
 where
  evaluationCycle
    | stopBits config == OneAndHalfStopBits = 7
    | otherwise = 15

txOutput :: UartConfig -> TxState -> (UartTxReady, Bit)
txOutput _ Idle = (Ready, 1)
txOutput _ (Start _ _) = (NotReady, 0)
txOutput _ (Data _ bitIndex dataWord) = (NotReady, dataWord ! bitIndex)
txOutput config (ParitySend _ dataWord) = (NotReady, expectedParity)
 where
  expectedParity
    | parity config == EvenParity = reduceXor dataWord
    | parity config == OddParity = complement (reduceXor dataWord)
    | parity config == MarkParity = 1
    | otherwise = 0
txOutput _ (StopOne _ _) = (NotReady, 1)
txOutput _ (StopTwo _ _) = (NotReady, 1)
