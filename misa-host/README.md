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
running MISA machine code, use the following. **Note that nothing can be plugged in to nor driving
the bidirectional bus at this point.**

```
make fpga-run FPGA_IMAGE=/path/to/memory.bin
```

Where `FPGA_IMAGE` specifies the path to a flat 64 KiB image produced by `misa-ld`. The make target
uploads the image to the attached Tiny Tapeout demo board, initializes a `PsramModel` with the image
contents, boots the MISA design, and then steps the clock until the core halts (or a very large
number of cycles are reached).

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

##### `@classmethod def connect(cls, name: str, tt: object = None, pmod: bool = False) -> object`

The intended constructor for `Board` objects, which performs pin checks, selects the design, and
stops the clock.

**Arguments**

- `name`: The name of the shuttle design to select.
- `tt`: The Tiny Tapeout `Demoboard` to interface with. By default, will instantiate a demoboard
  itself.
- `pmod`: Whether a memory Pmod is plugged in. The board cannot detect it, so it **must** be
  declared properly here. By default `pmod = True`, which prevents software memory models from
  driving the uio bus. **Never set `pmod = False` when external hardware is driving the uio bus.**
  
**Returns** the initialized `Board` object that can be used to perform other operations.

**Raises** `BoardError` if the shuttle has no design named `name`, if any input pin fails to read
back what the host drives on it (which means something else is driving the input bus), or if the
RP2350 cannot stop driving a uio pin.

##### `def boot(self, memory: object = None, pause: int = 0) -> None`

Performs the design boot sequence described in the ISA and hardware manual. After this method
returns, the design will be running with reset released, the bidirectional bus released (not being
driven by the host code), and the input bus set to grant the bidirectional bus to the design (along
with other input pins as described in the arguments list below).

`boot()` first releases the bidirectional pins and steps the clock once in reset, because the reset
is synchronous: a design that still holds the bus lets go of it only at that clock edge. Only then
does it drive the memory settings, under a `BUS_RELEASED` lease.

`boot()` stops any free-running clock and steps the clock itself, so the clock is stopped when it
returns, and the design only advances through `step()`, `run()`, or `start_pwm()`.

**Arguments**

- `device_select`: The value for `ui_in[3:2]`, which should be a `ChipSelect` member. By default,
  `ChipSelect.RAM_A`.
- `read_delay`: The memory controller read delay setting to reset the design under. See the "Clock
  and Timing" section of the hardware manual for more information about this setting. By default,
  `ReadDelay.ONE`.
- `tcem_preset`: The tCEM period preset setting to reset the design under. See the "Clock and
  Timing" section of the hardware manual for more information about this setting. By default,
  `TcemPreset.CLK_FREQ_4_5` / `TcemPreset.SCK_PERIODS_18`.
- `pause`: The value for `ui_in[7]`, which causes the design to pause at the first instruction
  boundary if set. This value is held after the boot completes, so the design can be set up but
  paused before executing its first instruction. Pausing does not stop the design from loading the
  reset vector address (or handling a fault related to that load).

##### `def set_rst(self, rst: int) -> None`

Holds the design in reset if `rst` is truthy, and releases it otherwise. `rst` is active-high, the
opposite of the `rst_n` pin it drives. The reset is synchronous, so the design only resets at the
next rising clock edge.

**Raises** `BoardError` if releasing reset would let the design claim the bus while the host drives
it (see Driving the Bidirectional Bus).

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
takes out a lease.

**Arguments**

- `nibble`: The 4-bit value to drive, or `None` to stop driving, as `release_uio()` does.

**Raises** `BoardError` if the design may drive the data lines at the next clock edge, or if the
clock is free-running.

##### `def release_uio(self) -> None`

Stops the host driving every bidirectional pin and ends its lease. The pull-ups that `connect()`
enables then hold high any pin that the design does not drive.

**Raises** `BoardError` if the RP2350 still drives a uio pin afterwards. `connect()` again resets
the pins.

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

**Returns** the levels on the bidirectional pins after the step, as `get_uio_out()` reads them.

**Raises** `BoardError` if the clock is free-running, or if the host still drives the data lines
after the last step ended a read frame. In that case it releases them first.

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

Starts the clock running freely at `hz` from the RP2350.

**Raises** `BoardError` if the host is driving the data lines, because it cannot keep up with a
free-running clock. Call `release_uio()` first. `run_ms()` and `unfreeze()` raise in the same way.

##### `def stop_pwm(self) -> None`

Stops the free-running clock, resets the RP2350 system clock with the SDK's `reset_system_clock()`,
and returns the clock pin to manual control with `stop_clock()`.

##### `def stop_clock(self) -> None`

Stops any free-running clock and holds the clock pin low under manual control, ready for `step()`.
Unlike `stop_pwm()`, it leaves the RP2350 system clock alone.

##### `def run_ms(self, ms: int, hz: int = CLOCK_HZ) -> None`

Runs the clock freely at `hz` for `ms` milliseconds, then stops it with `stop_pwm()`. The host
answers no memory traffic meanwhile, so the design sees only what is on the Pmod (or the pull-ups,
if nothing is plugged in).

##### `def freeze(self) -> None`

Stops a running design at an instruction boundary and takes back the memory bus, following "To stop
the clock as well" under Pausing the Core in the hardware manual: it pauses the core, waits for it
to stop, revokes the bus grant, waits for the design to release the bus, and then stops the clock.
It then steps the clock `SYNC_STAGES` times, so that the low grant has passed the design's
synchronizer. The clock must be free-running from `start_pwm()`. Afterwards the host may drive the
bus, for example to inspect memory.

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

Generated from the misa-hw sources and contains pin positions, field layouts, and state encodings
as useful named constants and classes.

#### Scalars

| Constant | Meaning |
|----|----|
| `CLOCK_HZ` | The clock the bitstream targets, set by `FPGA_CLOCK_HZ`, and the default `hz` of every `Board` method. |
| `SYNC_STAGES` | The flip-flops in the synchronizers on `bus_granted` and `pause`, so the clocks before the design sees them change. |
| `PAGE_BITS` | Address bits within a PSRAM page, inside which a burst wraps. |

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
| `TcemPreset` | The `tcem_preset` values, with aliases for both the slowest clock it is safe at (e.g. `CLK_FREQ_4_5`) and its SCK period limit (e.g. `SCK_PERIODS_18`). `TcemPreset.sck_periods(preset)` returns the limit for either variant. |
| `QspiDelayPeriods` | The SCK periods in each phase of a frame: `CMD`, `ADDR`, `WAIT` (read frames only), and `BYTE` (per data byte). |
| `QspiCmd` | The QSPI commands that the memory controller issues. |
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

Runs a memory image on the design from start to finish with a `PsramModel` serverd by the host. This
module **must not** be used with any external hardware connected to or driving the bidirectional
pins. The `run` function will cause the host code to drive the memory bus.

#### `CYCLE_LIMIT: int = 1_000_000`

The default cycle limit of `run_image()`.

#### `def run(name: str, path: str, tt: object = None, **options: object) -> None`

Connects to the board, runs an image with `run_image()`, and retires the board. **Do not** use this
function if anything is driving the bidirectional bus.

**Arguments**

- `name`: The name of the shuttle design to select, as for `Board.connect()`.
- `path`: The path of the image on the RP2350's filesystem.
- `tt`: The Tiny Tapeout `Demoboard`, as for `Board.connect()`.
- `options`: Keyword arguments passed on to `run_image()`: `limit`, `interrupts`, `device_select`,
  `read_delay`, and `tcem_preset`.

`make fpga-run` copies `FPGA_IMAGE` to `/misa-image.bin` on the board and calls `run('<design>',
'/misa-image.bin', <FPGA_RUN_ARGS>)`, so the options are given as above.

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
