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
