# clash-ips

Reusable Clash IP blocks.

## UART RX

Import `Clash.IP.UART.Rx` for the configurable core and construct a
`UartConfig`. The receiver emits `Just word` for one system clock when a full,
valid UART frame is received; words are held in a 9-bit container.

`Clash.IP.UART.Rx.Top` provides a standalone `topEntity` with a static 50 MHz,
115200 baud, 8N1 configuration. Generate Verilog with:

```sh
cabal run clash -- Clash.IP.UART.Rx.Top --verilog
```

The generated module is named `uartRx` and has ports `CLK`, `RST`, `EN`, `RX`,
`DOUT[8:0]`, and `VALID`.

## UART TX

`Clash.IP.UART.Tx.uartTx` uses a Moore machine with the same start, data,
parity, and stop phases as RX. Present `Just word` while its ready output is
`Ready` to send the configured low data bits, least-significant bit first.
Requests while busy are ignored. The serial line is high while idle.
`IgnoreParity` transmits a zero parity bit.

`Clash.IP.UART.Tx.Top` uses the same default 50 MHz, 115200 baud, 8N1
configuration. Its ports are `CLK`, `RST`, `EN`, `DIN[8:0]`, `VALID`, `READY`,
and `TX`; assert `VALID` with `DIN` while `READY` is high to submit a word.

```sh
cabal run clash -- Clash.IP.UART.Tx.Top --verilog
```
