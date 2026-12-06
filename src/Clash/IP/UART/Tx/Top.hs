module Clash.IP.UART.Tx.Top
  ( defaultUartConfig,
    adapter,
    topEntity,
  )
where

import Clash.IP.UART.Tx (UartTxReady (..), uartTx)
import Clash.IP.UART.Types
import Clash.Prelude

-- | Default standalone configuration: 50 MHz clock, 115200 baud, 8N1.
defaultUartConfig :: UartConfig
defaultUartConfig =
  UartConfig
    { clockFreq = 50000000,
      baudRate = 115200,
      dataBits = 8,
      parity = NoParity,
      stopBits = OneStopBit
    }

-- | Standalone UART TX IP top entity. Present 'DIN' with 'VALID' high
-- while 'READY' is high to start a frame.
topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System (BitVector 9) ->
  Signal System Bit ->
  (Signal System Bit, Signal System Bit)
topEntity clock reset enable dataInput validInput =
  withClockResetEnable clock reset enable $
    adapter (uartTx defaultUartConfig (liftA2 inputWord dataInput validInput))
 where
  inputWord dataWord valid
    | valid == 1 = Just dataWord
    | otherwise = Nothing

-- | Convert the core's ready flag to a top-level bit, followed by serial TX.
adapter ::
  (Signal dom UartTxReady, Signal dom Bit) ->
  (Signal dom Bit, Signal dom Bit)
adapter (ready, tx) = (fmap readyOutput ready, tx)
 where
  readyOutput Ready = 1
  readyOutput NotReady = 0

{-# ANN topEntity (Synthesize
  { t_name = "uartTx"
  , t_inputs = [PortName "CLK", PortName "RST", PortName "EN", PortName "DIN", PortName "VALID"]
  , t_output = PortProduct "" [PortName "READY", PortName "TX"]
  }) #-}
{-# OPAQUE topEntity #-}
