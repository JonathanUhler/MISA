# misa-host

MicroPython code that runs on the RP2350 host microprocessor of the Tiny Tapeout demonstration
board. The host code is responsible for managing the MISA design on an FPGA or silicon carrier
board, which includes the boot process, memory management, clock management, and any desired
inspection/snooping.

The host code provides a `Board` abstraction, among others, to make it easy to work with a hardware
deployment of MISA.

## Building and Uploading

Running `make host` will copy the host code to the project build directory, and auto-generate an
additional Python module with useful named constants. From there, `make host-upload` will copy all
those modules to the MicroPython filesystem on the attached Tiny Tapeout demo board.

The make variable `FPGA_CLOCK_HZ` sets both the FPGA bitstream's target clock and `CLOCK_HZ` in the
constants module, which is the default for every `hz` argument in the `Board` class.

## Quickstart

For full details on programming with the host code, see the Programmer API section. To get started
running MISA machine code from the host's memory model, use the following. **Note that nothing can
be plugged in to nor driving the bidirectional bus for this.**

```
make fpga-run FPGA_IMAGE=/path/to/memory.bin
```

Where `FPGA_IMAGE` specifies the path to a flat 64 KiB image produced by `misa-ld`. The make target
uploads the image to the attached Tiny Tapeout demo board, initializes a `PsramModel` with the image
contents, boots the MISA design, and then steps the clock until the core halts (or a very large
number of cycles are reached).

To run the image from a PSRAM on the QSPI Pmod instead, plug the Pmod in to the bidirectional bus
and set `FPGA_PMOD`:

```
make fpga-run FPGA_IMAGE=/path/to/memory.bin FPGA_PMOD=1
```

The host then loads the image into the PSRAM through the PIO, boots the design with its clock
running freely at `FPGA_CLOCK_HZ`, and waits until the core halts (or a time limit passes), before
it freezes the design and prints a summary.

To load a PSRAM without running it, hold the design off the bus and use `PsramPmod` from the board's
REPL:

```python
from misa.board import Board
from misa.pmod import PsramPmod

board = Board.connect("<design>", pmod = True)
board.retire()
with PsramPmod(board, device_select = 0) as psram:
    psram.init()
    psram.load("/misa-image.bin")
```

The make variable `FPGA_RUN_ARGS` can be used to pass additional arguments to the `misa.run.run()`
call that `fpga-run` performs. Any Python syntax is acceptable. See the Programmer API for more
information on the possible arguments.

## Programmer API

The MISA host code provides useful abstractions and libraries of constants to make interacting with
the design carrier board easier. The following APIs are all part of the `misa` module.

### `board.py`

Provides an abstraction of the Tiny Tapeout demo board that gives control over the three I/O buses,
the clock, and reset.

#### `class BoardError(Exception)`

An exception type that's raised by certain methods of the `Board` class to indicate errors.

#### `class Board`

A connection to the design on the demo board to easily interface with the three I/O buses.

#### `class Lease`

The host and the design share the uio pins, and `Board` refuses any call that might result in both
the host and design driving a pin. The host drives only the SPI data lines, through `drive_sd()`.
When the host starts driving them, `drive_sd()` reads `MEMORY_STATUS` and takes out a "lease," which
provides a reason for why the host may drive the pins. The lease is held until `release_uio()` is
called.

In any case where a lease cannot be taken, `drive_sd()` raises `BoardError` and drives nothing.
While a lease is held, the following are guaranteed:

- `set_rst()` and `set_ui_in()` refuse any change that would let the design claim the bus during a
  `BUS_RELEASED` lease.
- `step()` refuses to clock the design if the last step ended a `READ_FRAME` lease's frame, and
  releases the data lines before it raises.
- `start_pwm()` (and so `run_ms()` and `unfreeze()`) refuse to start a free-running clock, which the
  host cannot keep up with.

**Attributes**

- `BUS_RELEASED`: a bus lease that is taken out when `bus_claim` is low, and the design cannot claim
  the bus at the next clock edge either because `rst_n` is low or because `bus_granted` has been low
  for the `SYNC_STAGES` steps of its synchronizer.
- `READ_FRAME`: a bus lease that is taken out when the memory controller is in `WAIT`, `READ_DATA`,
  or `LOOKAHEAD`. The design is reading from the host, and it cannot drive the data lines until it
  has raised its chip select to end the frame.

##### `@classmethod def connect(cls, name: str, tt: object = None, *, pmod: bool = False) -> object`

The intended constructor for `Board` objects, which performs pin checks, selects the design, and
stops the clock.

**Arguments**

- `name`: The name of the shuttle design to select.
- `tt`: The Tiny Tapeout `Demoboard` to interface with. By default, will instantiate a demoboard
  itself.
- `pmod`: Whether a memory Pmod is plugged in. The board cannot detect it, so it **must** be
  declared properly here. **By default `pmod = False`, which allows the host to drive the bus**.
  
**Returns** the initialized `Board` object that can be used to perform other operations.

**Raises** `BoardError` if the shuttle has no design named `name`, if any input pin fails to read
back what the host drives on it (which means something else is driving the input bus), or if the
RP2350 cannot stop driving a uio pin.

##### `def boot(self, *, device_select: int = ChipSelect.RAM_A, read_delay: int = ReadDelay.ONE, tcem_preset: int = TcemPreset.CLK_FREQ_5, pause: int = 0, hz: int = CLOCK_HZ) -> None`

Performs the design boot sequence described in the ISA and hardware manual. After this method
returns, the design will be running with reset released, the bidirectional bus released (not being
driven by the host code), and the input bus set to grant the bidirectional bus to the design (along
with other input pins as described in the arguments list below).

`boot()` first releases the bidirectional pins and puts the design in reset. The reset is
synchronous, so a design that still holds the bus lets go of it only at a clock edge. If the clock
is free-running, `boot()` waits for the design to release the bus before it stops the clock, and it
then steps the clock once in reset. Only then does it drive the memory settings, under a
`BUS_RELEASED` lease.

Without a Pmod, `boot()` steps the clock itself and leaves it stopped, so the design only advances
through `step()`, `run()`, or `start_pwm()`. With a Pmod, it starts the clock at `hz` before it
grants the bus, because a clock stepped by hand would hold a chip select low past the PSRAM's tCEM,
so it returns with the design running.

**Arguments**

- `device_select`: The value for `ui_in[3:2]`, which should be a `ChipSelect` member. By default,
  `ChipSelect.RAM_A`.
- `read_delay`: The memory controller read delay setting to reset the design under. See the "Clock
  and Timing" section of the hardware manual for more information about this setting. By default,
  `ReadDelay.ONE`.
- `tcem_preset`: The tCEM period preset setting to reset the design under. See the "Clock and
  Timing" section of the hardware manual for more information about this setting. By default,
  `TcemPreset.CLK_FREQ_5` / `TcemPreset.SCK_PERIODS_20`.
- `pause`: The value for `ui_in[7]`, which causes the design to pause at the first instruction
  boundary if set. This value is held after the boot completes, so the design can be set up but
  paused before executing its first instruction. Pausing does not stop the design from loading the
  reset vector address (or handling a fault related to that load).
- `hz`: With a Pmod, the clock to run the design at, which must be at least
  `TcemPreset.min_clock_hz(tcem_preset)`. By default, `CLOCK_HZ`. It is not used without a Pmod.

**Raises** `BoardError`, before changing anything, if a Pmod is plugged in and `hz` is too slow for
`tcem_preset` (see `check_clock()`).

##### `def set_rst(self, rst: int) -> None`

Holds the design in reset if `rst` is truthy, and releases it otherwise. `rst` is active-high, the
opposite of the `rst_n` pin it drives. The reset is synchronous, so the design only resets at the
next rising clock edge.

The design latches its memory settings from the data lines again while it is in reset, so entering
reset makes the host forget the design's tCEM preset until `boot()` sets one.

**Raises** `BoardError` if releasing reset would let the design claim the bus while the host drives
it (see Driving the Bidirectional Bus), or if a Pmod is plugged in and the clock is free-running,
because the host no longer knows the design's preset (see `check_clock()`). Use `boot()` instead.

##### `def get_rst(self) -> int`

**Returns** 1 if the host is holding the design in reset, and 0 otherwise. This is the level the
host last drove rather than a read of the pin, so it is 1 until the first `set_rst()` call.

##### `def set_ui_in(self, ui_in: int) -> None`

Drives `ui_in` on the whole input bus. Build the value with `inputs()` and the `self.ui_in` current
view of the input bus.

**Raises** `BoardError` if raising `bus_granted` would let the design claim the bus while the host
drives it (see Driving the Bidirectional Bus).

##### `def get_ui_in(self) -> int`

**Returns** the input bus as read back from the pins.

##### `def pause(self) -> None`

Raises `ui_in[7]`, which stops the core at its next instruction boundary. The core sees the pin two
clocks after it changes, so the clock must run (or be stepped) before the core pauses. Pausing does
not stop the clock (see `freeze()` for that, and Pausing the Core in the hardware manual).

##### `def unpause(self) -> None`

Lowers `ui_in[7]`, so the core resumes two clocks later.

##### `def set_interrupt(self, level: int) -> None`

Drives the interrupt request, `ui_in[0]`, high if `level` is truthy and low otherwise. The core
synchronizes the pin and latches a pending interrupt on each rising edge, so the pin must fall again
before it can make another request.

##### `def drive_sd(self, nibble: int) -> None`

Drives `nibble` on the four QSPI data lines, where bit `i` is driven on SD`i`. The QSPI clock and
chip select are not driven. If the host is not already driving the data lines, `drive_sd()` first
takes out a lease. It refuses while the pins are lent with `lend_uio()`.

**Arguments**

- `nibble`: The 4-bit value to drive, or `None` to stop driving, as `release_uio()` does.

**Raises** `BoardError` if the design may drive the data lines at the next clock edge, or if the
clock is free-running.

##### `def release_uio(self) -> None`

Stops the host driving every bidirectional pin and ends its lease. The pull-ups that `connect()`
enables then hold high any pin that the design does not drive. Pins lent with `lend_uio()` are made
plain RP2350 inputs with pull-ups again first, which takes them back from the PIO.

**Raises** `BoardError` if the RP2350 still drives a uio pin afterwards. `connect()` again resets
the pins.

##### `def lend_uio(self, mask: int) -> None`

Lends the bidirectional pins in `mask` to another driver of the RP2350, such as the PIO that
`PsramPmod` uses, under a `BUS_RELEASED` lease. The borrower takes the pins over itself, so the
`Board` no longer controls or checks them until `release_uio()` takes them back. uio pin `i` is
RP2350 GPIO `Board.UIO_GPIO_BASE + i`. While the pins are lent, `drive_sd()` refuses to drive them,
and the lease guards `set_rst()`, `set_ui_in()`, and `start_pwm()` as usual.

**Arguments**

- `mask`: The uio pins to lend, one bit per pin.

**Raises** `BoardError` if `connect()` was not told that a Pmod is plugged in, if the host already
drives the bidirectional pins, or if no `BUS_RELEASED` lease can be taken (see `Lease`).

##### `def get_uo_out(self, view: int = None) -> int`

Reads the output bus, which carries one byte of the diagnostic view that `ui_in[6:4]` selects (see
Diagnostic Views in the hardware manual). The views are combinational, so the clock does not need to
be stepped to read a different view.

**Arguments**

- `view`: A `DiagView` to select for the read, after which the input bus goes back to `ui_in`. By
  default, reads the view that `ui_in` selects.

**Returns** the byte on `uo_out`.

##### `def get_uio_out(self) -> int`

**Returns** the values on the bidirectional pins (named by `UioPin.name()` and printed by
`decode_uio()`).

##### `def get_view_field(self, view: int, name: str) -> int`

Reads one field of a diagnostic view.

**Arguments**

- `view`: The `DiagView` to read.
- `name`: The `ViewField` to extract.

**Returns** the value of the field, shifted down to bit 0.

**Raises** `ValueError` if `view` has no field `name`.

##### `def get_view_word(self, low_view: int, high_view: int) -> int`

Reads a 16-bit value split across two views. The halves are two reads, so while the clock is running
they can come from different cycles.

**Arguments**

- `low_view`: The `DiagView` with the low byte.
- `high_view`: The `DiagView` with the high byte.

**Returns** the combined 16-bit value.

##### `def get_raw_outputs(self) -> bytes`

Reads every diagnostic view and the bidirectional pins.

**Returns** one byte per view, indexed by `DiagView`, followed by a last byte from `get_uio_out()`.
`decode_view()` and `decode_uio()` decode them, as `get_outputs()` does.

##### `def get_outputs(self) -> list`

Reads every diagnostic view and the bidirectional pins with `get_raw_outputs()`, and decodes them
for printing, as the `dump_views` demo does.

**Returns** one string per view, in `DiagView` order, followed by one for the uio pins. Each string
is the name (`DiagView.name()`, or `UIO`) right-aligned to 13 characters, a colon, and the value
decoded by `decode_view()` or `decode_uio()`, for example `' PC_LO: PC_LO=0xff'`.

##### Diagnostic View Getters

Shortcuts that read one value from the diagnostic views through `get_view_field()` or
`get_view_word()`. The 16-bit values share the caveat of `get_view_word()` about a free-running
clock.

| Method | **Returns** |
|----|----|
| `get_core_state() -> int` | The state of the core's state machine, a `CoreState` value. |
| `is_stopped() -> bool` | Whether the core state is in `STOPPED_STATES` on two reads in a row, since one read while the clock runs can catch the state as it changes. |
| `is_in_syscall() -> bool` | Whether the core is handling a system call (`CNTXT.InSc`). |
| `is_in_interrupt() -> bool` | Whether the core is handling an interrupt (`CNTXT.InIr`). |
| `is_interrupt_pending() -> bool` | Whether an interrupt is pending (`CNTXT.PendIr`). |
| `get_cause() -> int` | The `CAUSE` register. |
| `get_qspi_state() -> int` | The state of the memory controller, a `QspiState` value. |
| `get_device_select() -> int` | The memory device the controller addresses, a `ChipSelect` value decoded from `ui_in[3:2]`. |
| `is_bus_claimed() -> bool` | Whether the memory controller has claimed the memory bus. |
| `get_ring() -> int` | The raw `CNTXT.Ring` bit. |
| `get_pc() -> int` | The program counter. |
| `get_fault() -> int` | The `FAULT` register. |

##### `def wait_until(self, condition: object, failure: str, limit_ms: int = 100) -> None`

Polls `condition` once per millisecond until it returns true.

**Arguments**

- `condition`: A function of no arguments that returns whether to stop waiting.
- `failure`: What went wrong if `condition` never holds, which the error message follows with
  "within `limit_ms` ms", for example `"the core did not pause"`.
- `limit_ms`: How many times to poll before giving up.

**Raises** `BoardError` if `condition` never returns true.

##### `def step(self) -> int`

Steps the design by one clock cycle (a rising and then a falling edge). The clock pin must be under
manual control (after `connect()`, `boot()`, `stop_clock()`, or `stop_pwm()`), not free-running from
`start_pwm()`.

With a Pmod, `step()` only steps a design that cannot claim the bus: one held in reset, or one whose
`bus_granted` has been low for `SYNC_STAGES` steps (as after `freeze()`). Once the design opens a
memory frame, every step would hold its chip select low past the PSRAM's tCEM, so a design with a
Pmod runs from a free-running clock instead.

**Returns** the levels on the bidirectional pins after the step, as `get_uio_out()` reads them.

**Raises** `BoardError` if the clock is free-running, if a Pmod is plugged in and the design could
claim the bus, or if the host still drives the data lines after the last step ended a read frame. In
that case it releases them first.

##### `def run(self, memory: object, limit: int, interrupts: tuple = ()) -> int`

Steps the clock until the core stops or `limit` cycles pass, answering the design's memory traffic
from `memory` instead of a Pmod. On each cycle, `run()` applies any interrupt levels that are due,
steps the clock, hands the bidirectional pins to `memory`, drives or releases the data lines as
`memory` answers, and checks the core state.

`run()` selects the `CORE_STATUS` view, and returns once the core is `HALTED`, or also once it is
`PAUSED` if `pause` is already high when `run()` starts. Otherwise `PAUSED` does not end the run,
because the core still reports `PAUSED` for a few cycles after `pause` falls.

**Arguments**

- `memory`: A `PsramModel` or compatible object. After each clock, `run()` calls `memory.step()`
  with the result of `get_uio_out()`, which returns the nibble to drive on the data lines, or `None`
  to drive nothing.
- `limit`: The most cycles to step.
- `interrupts`: `(cycle, level)` pairs, in any order. Before stepping cycle number `cycle` (counting
  from 0), `run()` calls `set_interrupt(level)`. The pin keeps its last level after `run()` returns.

**Returns** the number of cycles stepped, which is `limit` if the core never stopped.

**Raises** whatever `memory.step()` raises, after releasing the data lines. A `PsramModel` raises
`PsramError` when the design breaks the QSPI protocol. `run()` also releases the data lines on any
other error, or on `KeyboardInterrupt`, and raises `BoardError` without stepping if `connect()` was
told that a Pmod is plugged in.

##### `def start_pwm(self, hz: int = CLOCK_HZ) -> None`

Starts the clock running freely at `hz` from the RP2350. With a Pmod and the design out of reset,
`hz` must pass `check_clock()` for the preset that `boot()` set.

**Raises** `BoardError` if the host is driving the data lines, because it cannot keep up with a
free-running clock (call `release_uio()` first), or if `check_clock()` refuses `hz`. `run_ms()` and
`unfreeze()` raise in the same way.

##### `def stop_pwm(self) -> None`

Stops the free-running clock and returns the clock pin to manual control with `stop_clock()`, and
then resets the RP2350 system clock with the SDK's `reset_system_clock()`.

**Raises** `BoardError` as `stop_clock()` does, with the clock still running.

##### `def stop_clock(self) -> None`

Stops any free-running clock and holds the clock pin low under manual control, ready for `step()`.
Unlike `stop_pwm()`, it leaves the RP2350 system clock alone.

With a Pmod, it refuses to stop a free-running clock while the design may hold the memory bus
(`bus_granted` is high with the design out of reset, or `bus_claim` is high), because a stopped
clock would hold a chip select low past the PSRAM's tCEM. `freeze()` stops such a design safely.
`connect()` stops the clock before it drives any input, while the design has only just been loaded
onto the FPGA.

**Raises** `BoardError` if a Pmod is plugged in and the design may hold the memory bus.

##### `def run_ms(self, ms: int, hz: int = CLOCK_HZ) -> None`

Runs the clock freely at `hz` for `ms` milliseconds, then stops it: through `freeze()` if a Pmod is
plugged in and the design may hold the memory bus, and with `stop_pwm()` otherwise. Without a Pmod,
the host answers no memory traffic meanwhile, so the design sees only the pull-ups.

##### `def freeze(self) -> None`

Stops a running design at an instruction boundary and takes back the memory bus, following "To stop
the clock as well" under Pausing the Core in the hardware manual: it pauses the core, waits for it
to stop, revokes the bus grant, waits for the design to release the bus, and then stops the clock.
The design lets go of the bus only once the low grant has passed its synchronizer, so `freeze()`
counts `bus_granted` as low for `SYNC_STAGES` steps without stepping the clock. The clock must be
free-running from `start_pwm()`. Afterwards the host may drive the bus, for example to inspect
memory with `PsramPmod`.

**Raises** `BoardError` if the core does not stop, or the design does not release the bus, within
100 ms each.

##### `def unfreeze(self, hz: int = CLOCK_HZ) -> None`

Resumes a design that `freeze()` stopped: starts the clock at `hz`, then grants the bus and lowers
`pause` in a single write.

**Raises** `BoardError` if the host still drives the bidirectional pins. Call `release_uio()` first
if the host has driven them since `freeze()`.

##### `def retire(self) -> None`

Leaves the board idle once a session is over: stops driving the bidirectional pins, drives every
input pin low (which revokes the bus grant and clears `pause` and the interrupt request), and holds
the design in reset. It does not stop the clock, but if the clock is stopped, it steps it once so
that the synchronous reset takes effect and the design lets go of the bus. `misa.run.run()` calls it
on the way out.

### `constants.py`

Generated from the misa-hw sources and contains pin positions, field layouts, and state encodings as
useful named constants and classes.

#### Scalars

| Constant | Meaning |
|----|----|
| `CLOCK_HZ` | The clock the bitstream targets, set by `FPGA_CLOCK_HZ`, and the default `hz` of every `Board` method. |
| `SYNC_STAGES` | The flip-flops in the synchronizers on `bus_granted` and `pause`, so the clocks before the design sees them change. |
| `PAGE_BITS` | Address bits within a PSRAM page, inside which a burst wraps. |
| `TCEM_NS` | The PSRAM's tCEM, the longest it may stay selected, in nanoseconds. Both the design's tCEM presets and `PsramPmod`'s frames keep within it. |

#### Classes

Each class is a namespace of plain constants, most of them mirroring an enumeration in misa-hw, so
its members are ints (strings for `ViewField`) rather than enum members. The values are listed in
the generated module and, for the pins and views, in the hardware manual.

| Class | Constants |
|----|----|
| `InputPin` | The positions of the `ui_in` fields. |
| `SettingsPin` | The positions of the memory settings on the uio bus during reset. |
| `UioPin` | The positions of uio pin of each Pmod signal. |
| `ChipSelect` | The memory devices on the Pmod. `ChipSelect.from_device_select(device_select)` returns the device that a `device_select` value (`ui_in[3:2]`) addresses. |
| `ReadDelay` | The encodings of the `read_delay` setting. |
| `TcemPreset` | The `tcem_preset` values, with aliases for both the slowest clock it is safe at (e.g. `CLK_FREQ_5`) and its SCK period limit (e.g. `SCK_PERIODS_20`). `TcemPreset.sck_periods(preset)` returns the limit and `TcemPreset.min_clock_hz(preset)` the slowest safe clock in Hz, for either variant. |
| `QspiDelayPeriods` | The SCK periods in each phase of a frame: `CMD`, `ADDR`, `WAIT` (read frames only), and `BYTE` (per data byte). |
| `QspiCmd` | The QSPI command codes: the two that the memory controller issues (`WRITE` and `FAST_READ`), those that the host uses to set up a PSRAM, and the other quad mode commands that an APS6404L accepts. |
| `DiagView` | The diagnostic views, numbered as `ui_in[6:4]` selects them. |
| `ViewField` | The names of the fields of the views. |
| `CoreState` | The encodings of the core's states. |
| `QspiState` | The encodings of the memory controller's states. |
| `FaultKind` | The Reason and Type fields of `CAUSE` (its bits 5:0) for each kind of exception. |
| `CntxtField` | The bit masks of the `CNTXT` fields. |

In `InputPin` and `SettingsPin`, single-bit fields a given just by their bit positions. Wider fields
are a pair of `*_SHIFT` and `*_WIDTH` constants. `inputs()` and `settings()` are usually easier than
shifting by hand.

MicroPython has no `enum`, so `UioPin`, `DiagView`, `CoreState`, and `QspiState` all implement the
following API to convert between string names and integer values:

- `name(value: int) -> str` returns a value's name, similar to `.name` for enum classes.
- `from_name(name: str) -> int` returns a name's value, similar to constructing an enum class.
- `values() -> tuple` returns every value, in ascending order.

`name()` and `from_name()` raise `KeyError` for anything that is not a member.

#### Tables

| Table | Contents |
|----|----|
| `UIO_SD` | The `UioPin` of SD0 through SD3, in order. |
| `UIO_CS` | The `UioPin` of each `ChipSelect`. |
| `VIEW_FIELDS` | The layout of each `DiagView` as `(name, shift, width)` tuples, from bit 0 up. |
| `FIELD_VALUE_CLASSES` | The class that names the values of each `ViewField` whose values have names (currently `CoreState` and `QspiState` for the two state fields). |

#### Functions

##### `def inputs(*, interrupt: int = 0, bus_granted: int = 0, device_select: int = 0, view: int = 0, pause: int = 0) -> int`

Packs fields into a value for the input bus, for `Board.set_ui_in()`. Every argument is keyword-only
and defaults to 0.

**Returns** the packed value.

**Raises** `ValueError` if a field does not fit in its width.

##### `def settings(*, read_delay: int = 0, tcem_preset: int = 0) -> int`

Packs the memory settings into the nibble that the host drives on the data lines while the design is
in reset (see Memory Settings in the hardware manual), for `Board.drive_sd()`. `read_delay` is a
`ReadDelay` value and `tcem_preset` is a `TcemPreset` value, both described under Clock Speed
Constraints in the hardware manual. Both arguments are keyword-only and default to 0.

**Returns** the packed nibble.

**Raises** `ValueError` if a setting does not fit in its width.

##### `def field_bits(name: str, value: int, shift: int, width: int) -> int`

**Returns** `value << shift`, the building block of `inputs()` and `settings()`.

**Raises** `ValueError`, naming the field `name`, if `value` does not fit in `width` bits.

##### `def view_field(view: int, value: int, name: str) -> int`

**Returns** the field `name` of `value`, a byte read from the `DiagView` `view`, shifted down to bit
0.

**Raises** `ValueError` if `view` has no field `name`.

##### `def decode_field(name: str, value: int) -> str`

**Returns** the name of `value` if the `ViewField` `name` has a class in `FIELD_VALUE_CLASSES` that
names it (such as `"HALTED"` for `CORE_STATE`), or `value` in hexadecimal otherwise.

##### `def decode_view(view: int, value: int) -> str`

**Returns** every field of `value`, a byte read from `view`, as space-separated `NAME=value` pairs
decoded with `decode_field()`, such as `QSPI_STATE=IDLE DEVICE_SELECT=0x0 BUS_CLAIM=0x1 RING=0x0`.

##### `def decode_uio(value: int) -> str`

**Returns** the level of each bidirectional pin in `value` as space-separated `NAME=level` pairs,
such as `CS_FLASH=1 SD0=1 SD1=1 SCK=0 SD2=1 SD3=1 CS_RAM_A=1 CS_RAM_B=1`.

### `run.py`

Runs a memory image on the design from start to finish, either from a `PsramModel` served by the
host, or from a PSRAM on the QSPI Pmod. With the memory model, the host drives the memory bus, so
nothing else may be connected to or driving the bidirectional pins.

#### `CYCLE_LIMIT: int = 1_000_000`

The default cycle limit of `run_image()`.

#### `TIME_LIMIT_MS: int = 10_000`

The default time limit of `run_pmod()`.

#### `def run(name: str, path: str, tt: object = None, pmod: bool = False, **options: object) -> None`

Connects to the board, runs an image with `run_pmod()` or `run_image()`, and retires the board.

**Arguments**

- `name`: The name of the shuttle design to select, as for `Board.connect()`.
- `path`: The path of the image on the RP2350's filesystem.
- `tt`: The Tiny Tapeout `Demoboard`, as for `Board.connect()`.
- `pmod`: Whether to run from a PSRAM on the Pmod with `run_pmod()`, rather than from the host's
  memory model with `run_image()`. **Do not** run from the model if anything is driving the
  bidirectional bus.
- `options`: Keyword arguments passed on to `run_pmod()` or `run_image()`.

`make fpga-run` copies `FPGA_IMAGE` to `/misa-image.bin` on the board and calls `run('<design>',
'/misa-image.bin', <FPGA_RUN_ARGS>)`, adding `pmod = True` if `FPGA_PMOD` is set, so the options are
given as above.

#### `def run_pmod(board: Board, path: str, limit_ms: int = TIME_LIMIT_MS, device_select: int = 0, read_delay: int = 0, tcem_preset: int = None, hz: int = CLOCK_HZ, sck_hz: int = PsramPmod.DEFAULT_SCK_HZ, verify: bool = True) -> int`

Holds the design in reset with `Board.retire()`, loads an image into a PSRAM with `PsramPmod.init()`
and `PsramPmod.load()`, boots `board` with its clock running at `hz`, waits until the core halts or
`limit_ms` milliseconds pass, and then stops the design with `Board.freeze()` and prints a summary
of the form:

```
<state> after <ms> ms at <hz> Hz (<cycles> cycles) with tcem_preset=<preset>, after a <load> ms load
PC=<pc> CAUSE=<cause> FAULT=<fault>
```

`<state>` is `HALTED`, or `PAUSED` if the time limit passed first. Like `run_image()`, it leaves the
design frozen rather than retired, so the diagnostic views and the PSRAM can still be read.

**Arguments**

- `board`: A `Board` connected with `pmod = True`.
- `path`: The path of the image on the RP2350's filesystem.
- `limit_ms`: The most milliseconds to let the design run.
- `device_select`: The `ui_in[3:2]` value, which picks the PSRAM to load and run from.
- `read_delay`: The `read_delay` memory setting, a `ReadDelay` value.
- `tcem_preset`: The `tcem_preset` memory setting, a `TcemPreset` value. By default, the fastest
  preset that `hz` is safe for, from `fastest_tcem_preset()`.
- `hz`: The clock to run the design at.
- `sck_hz`: The SCK frequency to load the PSRAM at, as for `PsramPmod`.
- `verify`: Whether to read the image back after loading it, as for `PsramPmod.load()`.

**Returns** the milliseconds that the design ran for.

**Raises** `BoardError` before loading anything if `hz` is too slow for `tcem_preset` (see
`Board.check_clock()`), or as `PsramPmod` and `Board.freeze()` do.

#### `def run_image(board: Board, path: str, limit: int = CYCLE_LIMIT, interrupts: tuple = (), device_select: int = 0, read_delay: int = 0, tcem_preset: int = 0) -> int`

Loads an image into a new `PsramModel`, boots `board` with it, runs it with `Board.run()` until the
core halts or `limit` cycles pass, and prints a summary. **Do not** use this function if anything is
driving the bidirectional bus.

The summary printed to stdout is of the form:

```
<state> after <cycles> cycles in <ms> ms (<rate> cycles/s), <frames> memory frames
PC=<pc> CAUSE=<cause> FAULT=<fault>
```

`<frames>` is the number of QSPI frames the design opened. Unlike `run()`, `run_image()` leaves the
board booted and does not call `retire()`, so the diagnostic views can still be read afterwards.

**Arguments**

- `board`: A connected `Board`.
- `path`: The path of the image on the RP2350's filesystem.
- `limit`: The most cycles to run, as for `Board.run()`.
- `interrupts`: The interrupt schedule, as for `Board.run()`.
- `device_select`: The `ui_in[3:2]` value, which also picks the chip select the model answers to.
- `read_delay`: The `read_delay` memory setting, a `ReadDelay` value.
- `tcem_preset`: The `tcem_preset` memory setting, a `TcemPreset` value. The model raises an error
  if the design holds a chip select low for longer than the preset allows.

**Returns** the number of cycles run, as `Board.run()` returns it.

**Raises** `PsramError` if the image is not exactly 64 KiB, or if the design breaks the QSPI
protocol.

### `pmod.py`

Drives the APS6404L PSRAMs on the QSPI Pmod from the host while the design is held off the bus. This
module resets the PSRAMs, puts them in quad mode, and reads and writes their memory. The Pmod's
flash is not supported.

#### `class PmodError(Exception)`

An exception type that's raised by `PsramPmod` and `QspiEngine` to indicate errors.

#### `class PsramPmod`

A connection to one PSRAM on the Pmod, made through PIO.

**Attributes**

- `DEFAULT_SCK_HZ`: The default target SCK frequency, 10 MHz.
- `MAX_SCK_HZ`: The fastest allowed target, 16 MHz, which is the fastest PIO QSPI clock that Tiny
  Tapeout's own Pmod flash scripts use on these pins.
- `FRAME_BYTES`: The most data bytes that one frame carries. It is even, so every frame of a read
  starts at an even address.

##### `def __init__(self, board: Board, device_select: int, sck_hz: int = DEFAULT_SCK_HZ, engine: object = None) -> None`

Creating a `PsramPmod` does not drive the pins (see `open()`).

**Arguments**

- `board`: A `Board` that was connected with `pmod = True`.
- `device_select`: The `ui_in[3:2]` value of the PSRAM to drive, as for `Board.boot()`. It must
  address `ChipSelect.RAM_A` or `ChipSelect.RAM_B`.
- `sck_hz`: The target SCK frequency. The PIO divides the RP2350 system clock by a whole number, so
  the clock that it uses is the fastest one at or below the target.
- `engine`: The `QspiEngine` (or compatible object) that runs the frames. By default, a new
  `QspiEngine`.

**Raises** `PmodError` if `device_select` addresses the flash, if `sck_hz` is not between 1 and
`MAX_SCK_HZ`, or if the longest frame would hold the chip select low past tCEM at that clock (below
about 7.5 MHz at the RP2350's default 150 MHz).

##### `def open(self) -> None`

Lends the data lines, SCK, and the PSRAM's chip select to the PIO with `Board.lend_uio()`, and
prepares the PIO. The design must already be held off the bus, either in reset (as `retire()` leaves
it) or with `bus_granted` revoked (as `freeze()` leaves it). `with PsramPmod(...) as psram:` calls
`open()` and then `close()` when `psram` goes out of scope.

**Raises** `BoardError` as `lend_uio()` does, or `PmodError` if PIO 2 already holds programs that
keep its GPIO base from moving.

##### `def close(self) -> None`

Stops the PIO and takes the pins back with `Board.release_uio()`, which leaves the chip select
pulled high.

##### `def init(self) -> None`

Prepares the PSRAM for the design by resetting it with `reset()`, checking it with `read_id()`, and
putting it in quad mode with `enter_quad()`. The PSRAM can start in either SPI or quad mode, for
example after an earlier session.

**Raises** `PmodError` if the PSRAM does not report a good die, naming what it answered, or noting
that nothing answered.

##### `def reset(self) -> None`

Sends Reset Enable and Reset in quad mode, which resets a PSRAM left in quad mode, and then again in
SPI mode, which is the reset that the datasheet requires after power-up. A PSRAM in SPI mode ignores
the quad pair. Afterwards the PSRAM is in SPI mode.

##### `def read_id(self) -> (int, int)`

Sends Read ID, which the PSRAM answers only in SPI mode.

**Returns** the manufacturer byte and the known good die byte, which is `0x5D` for a die that passed
its tests and `0x55` for one that failed. Nothing answering reads as `(0xFF, 0xFF)`.

##### `def enter_quad(self) -> None`

Sends Enter Quad Mode, which moves a PSRAM in SPI mode to quad mode.

##### `def write(self, address: int, data: object) -> None`

Writes `data` (bytes or another buffer) to the PSRAM in quad mode with `QspiCmd.WRITE`, as the
memory controller does.

**Raises** `PmodError` if the bytes do not all fit in the 64 KiB that MISA addresses.

##### `def read(self, address: int, count: int) -> bytearray`

Reads `count` bytes from the PSRAM in quad mode with `QspiCmd.FAST_READ` and its
`QspiDelayPeriods.WAIT` wait periods, as the memory controller does. Like the controller, it starts
a read from an odd address at the byte below it and drops that byte. The APS6404L returns the wrong
data after the first byte of a Fast Read that starts at an odd address (see the hardware manual's
`QspiController` section).

**Returns** the bytes read.

**Raises** `PmodError` if the bytes do not all fit in the 64 KiB that MISA addresses.

##### `def verify(self, address: int, data: object) -> None`

Reads the PSRAM back one page at a time and compares it with `data`.

**Raises** `PmodError` naming the first address that reads back differently.

##### `def load(self, path: str, verify: bool = True) -> None`

Writes the 64 KiB image at `path` to address 0, and then checks it with `verify()` unless `verify`
is false.

**Raises** `PsramError` if the file is not exactly 64 KiB, as `PsramModel.load()` does, or
`PmodError` as `verify()` does.

##### `@classmethod def probe(cls, board: Board, sck_hz: int = DEFAULT_SCK_HZ, engine: object = None) -> dict`

Resets each PSRAM on the Pmod and reads its ID, as a check of what is plugged in. Each PSRAM is left
in SPI mode, so call `init()` before using one.

**Returns** a dictionary from each PSRAM's `ChipSelect` to what `read_id()` returned for it.

### `pio.py`

The PIO programs that clock QSPI frames onto the uio pins, and the `QspiEngine` that runs them for
`PsramPmod`. It runs only under MicroPython. It uses state machine 0 of PIO 2, and moves that PIO's
GPIO base to 16 so that it reaches GPIO 32 (uio7), so nothing else may use PIO 2 while a `PsramPmod`
is open.

Before each frame the engine sets the state machine's `X` and `Y` to the frame's lengths, fills its
transmit FIFO while it is stopped, and then starts it, so the chip select falls only once the whole
frame is queued. The frame ends by pushing a word after the chip select rises. In quad mode each
nibble travels as a five-bit field of `uio[5:1]` (where SCK sits between SD1 and SD2), six fields to
a FIFO word.

#### `class QspiEngine`

##### `def __init__(self, sck_hz: int) -> None`

Picks the clock divider for `sck_hz`. The `sys_hz`, `divider`, and `sck_hz` attributes then hold the
system clock, the divider, and the resulting SCK frequency.

##### `def start(self) -> None` and `def stop(self) -> None`

Prepare PIO 2 (moving its GPIO base if needed), and stop it again and remove the programs that the
engine loaded.

##### `def select(self, lanes: int, cs_pin: int) -> None`

Sets up the state machine for SPI (`Lanes.SERIAL`) or quad (`Lanes.QUAD`) frames on the chip select
at uio pin `cs_pin`, which it drives high before enabling it.

##### `def frame(self, words: array, shift: int, n_out: int, n_in: int, replies: array) -> None`

Runs one frame: `n_out` SCK periods out from `words` (each shifted left by `shift`) and then `n_in`
in, and fills `replies` with the words that the state machine pushes.

**Raises** `PmodError` if the frame does not finish within 10 ms.
