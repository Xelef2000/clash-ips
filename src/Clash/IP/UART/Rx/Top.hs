module Clash.IP.UART.Rx.Top
  ( defaultUartConfig,
    adapter,
    topEntity,
  )
where

import Clash.IP.UART.Rx (UartRxResult (..), uartRx)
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

-- | Standalone UART RX IP top entity. 'DOUT' is zero when 'VALID' is low.
topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System Bit ->
  (Signal System (BitVector 9), Signal System Bit)
topEntity clock reset enable rxInput =
  withClockResetEnable clock reset enable (adapterTx (uartRx defaultUartConfig rxInput))

-- | Convert receiver events to the unchanged data/valid top-level interface.
-- Error events are intentionally not exposed at this interface.
adapterTx ::
  Signal dom (Maybe UartRxResult) ->
  (Signal dom (BitVector 9), Signal dom Bit)
adapterTx receivedResult = (fmap dataOutput receivedResult, fmap validOutput receivedResult)
 where
  dataOutput (Just (Received dataWord)) = dataWord
  dataOutput _ = 0

  validOutput (Just (Received _)) = 1
  validOutput _ = 0

{-# ANN topEntity (Synthesize
  { t_name = "uartRx"
  , t_inputs = [PortName "CLK", PortName "RST", PortName "EN", PortName "RX"]
  , t_output = PortProduct "" [PortName "DOUT", PortName "VALID"]
  }) #-}
{-# OPAQUE topEntity #-}
