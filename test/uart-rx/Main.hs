{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Clash.IP.UART.Rx (uartRx)
import Clash.IP.UART.Types
import Clash.Prelude
import qualified Prelude as P

main :: IO ()
main = do
  check "receives an 8N1 frame" received8N1 [Just 0x0A5]
  check "receives an even-parity frame with two stop bits" received7E2 [Just 0x053]
  check "rejects a frame with invalid parity" badParity []
  check "rejects a frame with an invalid stop bit" badStopBit []

-- The test clock is 16 Hz with a baud rate of 1, yielding one baudTick per
-- simulated clock. This makes each UART bit exactly sixteen samples long.
uart8N1 :: UartConfig
uart8N1 = UartConfig 16 1 8 NoParity OneStopBit

uart7E2 :: UartConfig
uart7E2 = UartConfig 16 1 7 EvenParity TwoStopBits

received8N1 :: [Maybe (BitVector 9)]
received8N1 = receive uart8N1 (frame [1, 0, 1, 0, 0, 1, 0, 1] [] [1])

received7E2 :: [Maybe (BitVector 9)]
received7E2 = receive uart7E2 (frame [1, 1, 0, 0, 1, 0, 1] [0] [1, 1])

badParity :: [Maybe (BitVector 9)]
badParity = receive uart7E2 (frame [1, 1, 0, 0, 1, 0, 1] [1] [1, 1])

badStopBit :: [Maybe (BitVector 9)]
badStopBit = receive uart8N1 (frame [1, 0, 1, 0, 0, 1, 0, 1] [] [0])

-- Include idle time on both sides: before the frame it brings the receiver
-- out of its reset state, and afterwards it lets the final stop sample occur.
receive :: UartConfig -> [Bit] -> [Maybe (BitVector 9)]
receive cfg serialBits = P.filter isJust (sampleN @System sampleCount (uartRx cfg input))
 where
  input = fromList (idle P.++ P.concatMap (P.replicate 16) serialBits P.++ idle)
  idle = P.replicate 64 1
  sampleCount = P.length idle * 2 + P.length serialBits * 16

frame :: [Bit] -> [Bit] -> [Bit] -> [Bit]
frame dataBits parityBits stopBits = 0 : dataBits P.++ parityBits P.++ stopBits

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing = False

check :: (Eq a, Show a) => P.String -> a -> a -> IO ()
check label actual expected
  | actual == expected = pure ()
  | otherwise = P.error (label P.++ "\n  expected: " P.++ show expected P.++ "\n  but got:  " P.++ show actual)
