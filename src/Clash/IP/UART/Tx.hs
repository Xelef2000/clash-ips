module Clash.IP.UART.Tx
  ( uartTx,
    UartTxReady
  )
where

import Clash.IP.UART.Types
import Clash.IP.UART.Utils
import Clash.Prelude

data UartTxReady = Ready | NotReady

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
  nextState Idle _           = Idle
  nextState s    (True, _)   = txStep cfg s 0
  nextState s    _           = s
     


data TxState
  = Idle
  | Start (Index 16) (Vec 3 Bit) (BitVector 9)
  | Data (Index 16) (Vec 3 Bit) (Index 9) (BitVector 9)
  | ParitySend (Index 16) (Vec 3 Bit) (BitVector 9)
  | StopOne (Index 16) (Vec 3 Bit) (BitVector 9)
  | StopTwo (Index 16) (Vec 3 Bit) (BitVector 9)
  deriving (Generic, NFDataX, Eq)


txStep :: 
  UartConfig -> 
  TxState ->
  BitVector 9 ->
  TxState
txStep = undefined


txOutput :: 
  UartConfig -> 
  TxState ->
  (UartTxReady, Bit)

txOutput _ Idle = (Ready, 0)

txOutput _ _ = undefined