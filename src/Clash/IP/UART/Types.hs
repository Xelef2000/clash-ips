module Clash.IP.UART.Types
  ( UartConfig (..),
    UartParity (..),
    UartStopBits (..),
  )
where

import Clash.Prelude

-- | UART parity mode. 'IgnoreParity' samples and discards the parity bit.
data UartParity
  = NoParity
  | EvenParity
  | OddParity
  | MarkParity
  | SpaceParity
  | IgnoreParity
  deriving (Show, Eq, Generic)

data UartStopBits
  = OneStopBit
  | OneAndHalfStopBits
  | TwoStopBits
  deriving (Show, Eq, Generic)

-- | Static UART configuration for 'Clash.IP.UART.Rx.uartRx'.
--
-- 'dataBits' may be from one through nine. Received words are always
-- returned in a nine-bit container, least-significant bit first.
data UartConfig = UartConfig
  { clockFreq :: Unsigned 32,
    baudRate :: Unsigned 32,
    dataBits :: Unsigned 4,
    parity :: UartParity,
    stopBits :: UartStopBits
  }
  deriving (Show, Eq, Generic)
