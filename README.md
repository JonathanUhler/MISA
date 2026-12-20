# MISA

Minimal Instruction Set Architecture (MISA) is a limited instruction set and computer architecture
designed for educational purposes. The ultimate design goal is to apply a large set of the knowledge
from the average computer science undergraduate degree into one project.

## Project Components

The project includes the following software applications:

- `misa-ar`: An archiver to bundle several object files together
- `misa-as`: An assembler for the MISA instruction set that produces object files
- `misa-ld`: A linker to produce flat binaries from one or more object files
- `misa-nm`: A program to list symbol names imported and exported by object files
- `misa-objdump`: A program to disassemble object files and flat binaries into assembly
- `misa-pr`: A preprocessor to add additional functionality to the assembly pipeline
- `misa-spec`: A behavioral model of the MISA instruction set in Lean4, intended to be used as a
  reference 'correct'/'golden' implementation of the architecture.
  
A hardware design is also available in `misa-hw`, which implements a basic MISA processor with the
core architecutre and all architectural extensions.

`misa-host` holds the MicroPython code for the RP2350 on the Tiny Tapeout demo board, which drives
the design on the FPGA kit (and later the chip).

## Documentation

The `docs` directory includes a full specification of the project, including the ISA manual and
notes about the workings/development of the build toolchain and simulators.

## Building and Testing

Building the MISA toolchain requires:

- Stack 3.3.0 or later
- A recent Haskell compiler
- Lake 5.0.0 or later
- A recent Lean compiler
- Python 3.11 or later

Elaborating to the `misa-tt` submodule and building the FPGA bitstream additionally requires:

- A recent OSS CAD Suite installation

All necessary Python packages (including `misa-cli` and `misa-hw` themselves) will be installed into
a local virtual environment when the project is built.

The MISA project uses GNU Make as its build platform. For full information about what you can do
with the Makefile, type `make help`. To get started immediately, the following targets cover most of
the project:

- `make` will build the toolchain, `misa-spec` functional model, and set up the Python virtual
  environment with the toolchain and hardware installed.
- `make test` will run the hardware tests. Refer to `misa-hw/tests/README.md` for more information
  about the testing methodology.
- `make tools-check` will tell you which dependencies you are missing for the hardware-related
  Makefile targets.
- `make tt` will elaborate the Amaranth design and populate the Tiny Tapeout datasheet documentation
  in the `misa-tt` submodule. `make tt-check` will verify that the submodule is up-to-date with this
  repository.
- `make fpga fpga-upload host-upload` will build build an iCE40 bitstream from the elaborated
  Verilog in `misa-tt` and upload it (along with host MicroPython code) to a Tiny Tapeout FPGA
  development kit connected over USB.

## Usage

MISA is a fully-functional computer architecture. Given enough memory (e.g. through memory-mapped
paging of the 64kB address space), and arbitrary-width software integers, it would be Turing
complete.

### Software Demo

As a basic demo of functionality, here's MAXIM CRC8 as a complete program:

```asm
// File: crc8.S

    .section text
Reset_Handler:
    SET2 RSCRATCH 0x01FF
    WSR SADDR RSCRATCH      // Initialize stack pointer
    SET2 RAB message
    CALL crc8               // RT = crc8(&message)
    HALT RT                 // exit(RT)

crc8:
    PUSHS RADDR
    SET RT 0
_crc8_loop:                 // while (*RAB != '\00')
    LD RC RA 0
    CMP RC R0
    JMPI EQUAL _crc8_done
    CALL crc8_update        // RT = crc8_update(RT, RC)
    INC RB
    ADC RA RA R0            // RAB++
    GOTO _crc8_loop
_crc8_done:
    POPS RADDR
    RET

crc8_update:
    XOR RT RT RC            // crc ^= byte
    SET RD 8                // RD = bit counter
    SET RE 0x8C
_crc8_update_bit:
    CLR                     // Shift 0 into top...
    RRC RT RT               // ...and the low bit out into FLAGS.C
    JMPI BELOW _crc8_update_skip
    XOR RT RT RE
_crc8_update_skip:
    DEC RD
    JMPI NOT_EQUAL _crc8_update_bit
    RET

Fault_Handler:
    RSR CAUSE RA RB
    HALT RB

.section rodata
message:
    .asciiz "123456789"

.section vectors
    .space 12               // Reserved
    .addr Fault_Handler     // Fault
    .addr Reset_Handler     // Reset
```

The program can be built with `misa-as crc8.S -o crc8.bin -l="-g crc8.g"`, which produces a flat
binary file and an object file with debug symbols. Start the MISA debugger with `misa-db` and then
execute the following commands to load, inspect, and run the program:

```
load crc8.bin
symbol-file crc8.g
disassemble
continue
info registers
```

Once the program halts (at `PC = 0xC010` after 943 instructions), the value of the `CAUSE` register
will be `0xA101`, indicating a `HALT` instruction was executed with the return code `0xA1`, which is
the CRC8 value of the `message` string.

### Hardware Demo

With a [Tiny Tapeout FPGA development
kit](https://store.tinytapeout.com/products/FPGA-Development-Kit-p813805747) and no extra hardware,
you can see the MISA architecture run actual hardware cycles. Set up the FPGA by plugging it in, and
then running `make host fpga host-upload fpga-upload`. Those targets will build the iCE40 bitstream,
the host MicroPython code, and then upload both to the FPGA.

Running `make fpga-connect` will connect to the MicroPython REPL console. From there, the following
runs the most basic demo:

```python3
from misa.demos.dump_views import run; run("tt_um_jonathanuhler_misa")
```

The `dump_views` demo steps the FPGA for 38 cycles which, with no memory connected, allows the core
to read the reset vector address (which will be `0xFFFF` because the bidirectional bus is pulled up)
and attempt to fetch the first instruction. The spurious fetch at `0xFFFF` will cause a "PC
overflow" fault, which can be observed in the `CAUSE` and `FAULT` registers on the last cycle of the
demo:

```
  |    CORE_STATUS:  CORE_STATE=VECTOR_LO IN_SC=0x0 IN_IR=0x0 PEND_IR=0x0
  |       CAUSE_LO:  CAUSE_LO=0xa
  |       CAUSE_HI:  CAUSE_HI=0x0
  |  MEMORY_STATUS:  QSPI_STATE=IDLE DEVICE_SELECT=0x0 BUS_CLAIM=0x1 RING=0x0
  |          PC_LO:  PC_LO=0xff
  |          PC_HI:  PC_HI=0xff
  |       FAULT_LO:  FAULT_LO=0xff
  |       FAULT_HI:  FAULT_HI=0xff
  |            UIO:  CS_FLASH=1 SD0=1 SD1=1 SCK=0 SD2=1 SD3=1 CS_RAM_A=1 CS_RAM_B=1
```

Actual programs can also be run using either a software memory model on the host RP2350 or a [QSPI
Pmod](https://store.tinytapeout.com/products/QSPI-Pmod-p716541602). Run `make fpga-run
FPGA_IMAGE=/path/to/memory.bin [FPGA_PMOD=1]`, where a 64 KiB memory file produced by the MISA
linker is available at `/path/to/memory.bin`. Set `FPGA_PMOD` when the Pmod is plugged in, and take
care to not plug in anything otherwise. Running programs will the Pmod will produce a small set of
diagnostics:

```
$ make fpga-run FPGA_IMAGE=programs/bringup/bin/firsttest.bin FPGA_PMOD=1
HALTED after 4 ms at 12000000 Hz with tcem_preset=1
PC=0xc002 CAUSE=0x1 FAULT=0x0
```
