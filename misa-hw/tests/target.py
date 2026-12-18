from abc import ABC, abstractmethod
from dataclasses import astuple, dataclass
from typing import ClassVar

from amaranth import Cat, Module, Value
from amaranth.sim import Simulator

from misa_hw.init import CoreInit
from misa_hw.misa_core import CORE_STATE_CODES, CoreState, MisaCore
from misa_hw.qspi_controller import TCEM_PRESETS, ReadDelay
from misa_hw.tt_um_misa import TtUmMisa

from memory import MemMap, MemoryBfm, MemoryLatency
from pmod import PmodBus, PmodDevice
from state import CSR_REG_NAMES, MPU_REGION_COUNT, MisaState


HALTED_CODE: int = CORE_STATE_CODES[CoreState.HALTED]

TOP_HALF_PERIOD: float = 0.5e-6

CYCLES_PER_BOUNDARY: int = 512
DEFAULT_MAX_CYCLES: int = 1 << 20

INT_PIN_LEAD: int = 2

INT_PIN_FIRST: int = 1

POWER_UP_RESET_CYCLES: int = 4


@dataclass(frozen = True)
class IntPulse:

    boundary: int = None
    after: int = 0
    cycles: int = 1


    def __post_init__(self) -> None:
        if (self.boundary is not None) and (self.boundary < 0):
            raise ValueError(f"IntPulse boundary {self.boundary} is not a boundary index; pass "
                             f"None to anchor to the start of the run")
        if (self.after < 0):
            raise ValueError(f"IntPulse after {self.after} would raise the pin before the cycle it "
                             f"is anchored to, which the run has already left")
        if (self.cycles < 1):
            raise ValueError(f"IntPulse cycles {self.cycles} never raises the pin")


def pin_for_step(step: int) -> IntPulse:
    if (step < 0):
        raise ValueError(f"there is no oracle step {step} to land an interrupt on")
    if (step == 0):
        return IntPulse(None, INT_PIN_FIRST)
    return IntPulse(step - 1)


def pin_schedule(steps: tuple) -> tuple:
    return tuple(pin_for_step(step) for step in steps)


class PinDriver:

    def __init__(self, pulses: tuple) -> None:
        for pulse in pulses:
            if (not isinstance(pulse, IntPulse)):
                raise TypeError(
                    f"{pulse!r} is not an IntPulse; the design side of an interrupt schedule is a "
                    f"pin assertion, not an oracle step index (see pin_for_step)"
                )
        self.pulses: tuple = tuple(pulses)
        self.windows: list = []
        self.fired: list = []
        self.driven: int = 0


    def anchor(self, boundary: int, cycle: int) -> None:
        for pulse in self.pulses:
            if (pulse.boundary == boundary):
                rise: int = cycle + pulse.after
                if (boundary is not None):
                    rise = max(rise, INT_PIN_FIRST)
                self.windows.append((rise, rise + pulse.cycles))
                self.fired.append(pulse)


    def at(self, cycle: int) -> int:
        return int(any((rise <= cycle) and (cycle < fall) for rise, fall in self.windows))


    def unfired(self) -> tuple:
        return tuple(pulse for pulse in self.pulses if (pulse not in self.fired))


def sample_core(ctx: object, core: MisaCore, memory: bytes, halted: bool) -> MisaState:
    csr_file: object = core.csr_reg_file
    mpu: object = csr_file.mpu_unit
    index: int = ctx.get(mpu.index)
    regions: list = [ctx.get(mpu.regions[slot]) for slot in range(MPU_REGION_COUNT)]
    regions[index] = ctx.get(mpu.read_data)

    return MisaState(
        gp_regs = tuple(ctx.get(signal) for signal in core.gp_reg_file.gp_regs),
        csrs = {
            name: ctx.get(core.cntxt_data if (name == "cntxt") else getattr(csr_file, name))
            for name in CSR_REG_NAMES
        },
        mpu_regions = tuple(regions),
        mpu_index = index,
        pc = ctx.get(core.pc),
        halted = halted,
        memory = memory
    )


class RunResult:

    def __init__(self, states: list, bfm: MemoryBfm, cycles: int, boundaries: int = None,
                 boundary_cycles: tuple = (), pin: PinDriver = None, pmod: PmodBus = None) -> None:
        self.states: list = states
        self.bfm: MemoryBfm = bfm
        self.pmod: PmodBus = pmod
        self.cycles: int = cycles
        self.boundaries: int = (len(states) - int(self.halted)) if (boundaries is None) \
            else boundaries
        self.boundary_cycles: tuple = boundary_cycles
        self.pin: PinDriver = pin


    @property
    def halted(self) -> bool:
        return bool(self.states) and self.states[-1].halted


    def observed(self) -> int:
        return self.boundaries + int(self.halted)


class PackedView:

    def __init__(self, signals: tuple) -> None:
        self.value: Value = Cat(*signals)
        self.widths: tuple = tuple(len(signal) for signal in signals)


    def unpack(self, packed: int) -> list:
        fields: list = []
        for width in self.widths:
            fields.append(packed & ((1 << width) - 1))
            packed >>= width
        return fields


    def pack(self, fields: tuple) -> int:
        packed: int = 0
        offset: int = 0
        for width, field in zip(self.widths, fields):
            packed |= (field & ((1 << width) - 1)) << offset
            offset += width
        return packed


@dataclass
class _BusViews:
    caps: PackedView
    data: PackedView
    request: PackedView
    probe: PackedView


class _RunContext:

    def __init__(self, bfm: MemoryBfm, steps: int, max_cycles: int, record: bool,
                 pin: PinDriver, linger: int) -> None:
        self.bfm: MemoryBfm = bfm
        self.steps: int = steps
        self.max_cycles: int = max_cycles
        self.record: bool = record
        self.pin: PinDriver = pin
        self.linger: int = linger
        self.states: list = []
        self.boundaries: int = 0
        self.boundary_cycles: list = []
        self.cycles: int = 0
        self.lingered: int = 0
        self.failure: str = None


    def boundary(self) -> None:
        self.pin.anchor(self.boundaries, self.cycles)
        self.boundaries += 1
        if (self.record):
            self.boundary_cycles.append(self.cycles)


    def ends_here(self) -> bool:
        return (self.steps is not None) and (self.boundaries > self.steps)


    def wanted(self) -> bool:
        return (self.record) or (self.ends_here())


class Target(ABC):

    name: str
    builds: int


    @abstractmethod
    def run(self, image: bytes, init: CoreInit, steps: int, pin: tuple,
            memmap: MemMap, latency: MemoryLatency = None, reset_extns: int = None,
            max_cycles: int = None, record: bool = True, linger: int = 0) -> RunResult:
        ...


class AmaranthTarget(Target):

    name: str = "amaranth"


    def __init__(self) -> None:
        self.builds: int = 0
        self._cache: dict = {}
        self._context: _RunContext = None


    def _key(self, init: CoreInit, reset_extns: int) -> tuple:
        return (reset_extns, None if (init is None) else astuple(init))


    def _build(self, init: CoreInit, reset_extns: int) -> tuple:
        self.builds += 1
        core: MisaCore = MisaCore(init, reset_extns = reset_extns)
        module: Module = Module()
        module.submodules.core = core

        simulator: Simulator = Simulator(module)
        simulator.add_clock(1e-6)

        views: _BusViews = _BusViews(
            caps = PackedView((core.mem_mapped, core.mem_caps)),
            data = PackedView((core.mem_ready, core.mem_read_data)),
            request = PackedView((
                core.mem_addr, core.mem_request, core.mem_write_enable, core.mem_write_data
            )),
            probe = PackedView((core.state_data, core.boundary_data))
        )

        async def drive(ctx: object) -> None:
            await self._drive(ctx, core, views)

        simulator.add_testbench(drive)
        return (core, simulator)


    async def _drive(self, ctx: object, core: MisaCore, views: _BusViews) -> None:
        context: _RunContext = self._context
        bfm: MemoryBfm = context.bfm
        pin: PinDriver = context.pin
        pin.anchor(None, 0)

        while (True):
            addr: int = ctx.get(core.mem_addr)
            mapped, caps = bfm.responses(addr)
            ctx.set(views.caps.value, views.caps.pack((mapped, caps)))

            settled, request, write, write_data = views.request.unpack(
                ctx.get(views.request.value)
            )
            if (settled != addr):
                context.failure = (
                    f"mem_addr moved from {addr:#06x} to {settled:#06x} when the capability "
                    f"response was driven; the BFM answers the address it saw first, so it "
                    f"cannot be a function of mem_mapped or mem_caps"
                )
                return

            ready, data = bfm.settle(
                context.cycles, addr, bool(request), bool(write), write_data
            )
            ctx.set(views.data.value, views.data.pack((ready, data)))

            state, boundary = views.probe.unpack(ctx.get(views.probe.value))

            if (state == HALTED_CODE):
                if (context.lingered >= context.linger):
                    context.states.append(sample_core(ctx, core, bfm.snapshot(), True))
                    return
                context.lingered += 1
            elif (boundary):
                context.boundary()
                if (context.wanted()):
                    context.states.append(sample_core(ctx, core, bfm.snapshot(), False))
                if (context.ends_here()):
                    return

            level: int = pin.at(context.cycles)
            if (level != pin.driven):
                ctx.set(core.interrupt, level)
                pin.driven = level

            context.cycles += 1
            if (context.cycles > context.max_cycles):
                context.failure = (
                    f"no halt and no further boundary after {context.max_cycles} cycles "
                    f"({context.boundaries} boundaries so far, requested {context.steps}, "
                    f"state_data={state}, mem_addr={addr:#06x}); the core is stuck"
                )
                return
            await ctx.tick()


    def run(self, image: bytes, init: CoreInit, steps: int, pin: tuple,
            memmap: MemMap, latency: MemoryLatency = None, reset_extns: int = None,
            max_cycles: int = None, record: bool = True, linger: int = 0) -> RunResult:
        key: tuple = self._key(init, reset_extns)
        fresh: bool = key not in self._cache
        if (fresh):
            self._cache[key] = self._build(init, reset_extns)
        core, simulator = self._cache[key]

        if (max_cycles is None):
            max_cycles = DEFAULT_MAX_CYCLES if (steps is None) \
                else CYCLES_PER_BOUNDARY * (steps + 2)

        self._context = _RunContext(MemoryBfm(image, memmap, latency), steps, max_cycles, record,
                                    PinDriver(pin), linger)
        if (not fresh):
            simulator.reset()
        simulator.run()

        context: _RunContext = self._context
        if (context.failure):
            raise RuntimeError(f"{self.name}: {context.failure}")

        unfired: tuple = context.pin.unfired()
        if (unfired):
            raise RuntimeError(
                f"{self.name}: {unfired} never raised the pin, because the run passed through "
                f"{context.boundaries} boundaries and the pulse is anchored to one it never "
                f"reached; an interrupt schedule which cannot fire would pass for the wrong reason"
            )

        return RunResult(context.states, context.bfm, context.cycles, context.boundaries,
                         tuple(context.boundary_cycles), context.pin)


class Board:

    UI_INTERRUPT: ClassVar[int] = 0
    UI_BUS_GRANTED: ClassVar[int] = 1
    UI_DEVICE_SHIFT: ClassVar[int] = 2
    UI_VIEW_SHIFT: ClassVar[int] = 4
    UI_PAUSE: ClassVar[int] = 7
    DEVICE_CODES: ClassVar[dict] = {
        PmodDevice.RAM_A: 0b00, PmodDevice.RAM_B: 0b01, PmodDevice.FLASH: 0b10
    }
    SETTING_READ_DELAY_SHIFT: ClassVar[int] = 0
    SETTING_TCEM_PRESET_SHIFT: ClassVar[int] = 2


    def __init__(self, device: PmodDevice = PmodDevice.RAM_A, device_code: int = None,
                 read_delay: ReadDelay = ReadDelay.ONE, tcem_preset: int = 1) -> None:
        self.device: PmodDevice = device
        self.device_code: int = self.DEVICE_CODES[device] if (device_code is None) \
            else device_code
        self.read_delay: ReadDelay = read_delay
        self.tcem_preset: int = tcem_preset
        self.granted: bool = True
        self.view: int = 0
        self.reset: bool = False
        self.interrupt: int = 0
        self.paused: bool = False


    def ui_in(self) -> int:
        return (self.interrupt << self.UI_INTERRUPT) | (int(self.granted) << self.UI_BUS_GRANTED) \
            | (self.device_code << self.UI_DEVICE_SHIFT) | (self.view << self.UI_VIEW_SHIFT) \
            | (int(self.paused) << self.UI_PAUSE)


    def settings(self) -> int:
        return (self.read_delay << self.SETTING_READ_DELAY_SHIFT) \
            | (self.tcem_preset << self.SETTING_TCEM_PRESET_SHIFT)


    def host_sd(self) -> int:
        return self.settings() if (self.reset) else None


    def cycle(self, run: "TopRun") -> None:
        ...


class _TopRunContext(_RunContext):

    def __init__(self, pmod: PmodBus, board: Board, steps: int, max_cycles: int, record: bool,
                 pin: PinDriver, linger: int, host: object) -> None:
        super().__init__(None, steps, max_cycles, record, pin, linger)
        self.pmod: PmodBus = pmod
        self.board: Board = board
        self.host: object = host
        self.error: AssertionError = None


class TopRun:

    def __init__(self, ctx: object, top: TtUmMisa, context: _TopRunContext) -> None:
        self.ctx: object = ctx
        self.top: TtUmMisa = top
        self.core: MisaCore = top.misa_core
        self.context: _TopRunContext = context
        self.pmod: PmodBus = context.pmod
        self._ui_in: int = None
        self._rst_n: int = None


    @property
    def cycles(self) -> int:
        return self.context.cycles


    @property
    def boundaries(self) -> int:
        return self.context.boundaries


    def apply(self) -> None:
        board: Board = self.context.board
        ui_in: int = board.ui_in()
        if (ui_in != self._ui_in):
            self.ctx.set(self.top.ui_in, ui_in)
            self._ui_in = ui_in
        rst_n: int = int(not board.reset)
        if (rst_n != self._rst_n):
            self.ctx.set(self.top.rst_n, rst_n)
            self._rst_n = rst_n


    def view(self, view: int) -> int:
        self.context.board.view = view
        self.apply()
        return self.ctx.get(self.top.uo_out)


    def restart(self) -> None:
        context: _TopRunContext = self.context
        context.states = []
        context.boundaries = 0
        context.boundary_cycles = []
        context.lingered = 0


class TopTarget(Target):

    name: str = "top"


    def __init__(self, tcem_presets: tuple = TCEM_PRESETS, round_trip: int = 0,
                 host_memory: type = None) -> None:
        if (host_memory is not None) and (round_trip != 0 or tuple(tcem_presets) != TCEM_PRESETS):
            raise ValueError("the board's memory model answers in the cycle it is stepped, with "
                             "the design's own tCEM presets")
        self.tcem_presets: tuple = tuple(tcem_presets)
        self.round_trip: int = round_trip
        self.host_memory: type = host_memory
        self.builds: int = 0
        self._cache: dict = {}
        self._context: _TopRunContext = None


    def max_select(self, board: Board) -> int:
        return 2 * self.tcem_presets[board.tcem_preset]


    def _build(self, init: CoreInit, reset_extns: int) -> tuple:
        self.builds += 1
        top: TtUmMisa = TtUmMisa(init, reset_extns, self.tcem_presets)
        simulator: Simulator = Simulator(top)

        async def drive(ctx: object) -> None:
            try:
                await self._drive(ctx, top)
            except AssertionError as error:
                self._context.error = error

        simulator.add_testbench(drive)
        return (top, simulator)


    async def _drive(self, ctx: object, top: TtUmMisa) -> None:
        context: _TopRunContext = self._context
        pmod: PmodBus = context.pmod
        board: Board = context.board
        pin: PinDriver = context.pin
        run: TopRun = TopRun(ctx, top, context)
        probe: PackedView = PackedView((top.misa_core.state_data, top.misa_core.boundary_data))
        await self._power_up(ctx, top, board)
        pin.anchor(None, 0)
        run.apply()

        while (True):
            board.cycle(run)
            run.apply()
            self._step_pmod(ctx, top, pmod, board)

            state, boundary = probe.unpack(ctx.get(probe.value))
            memory: bytes = None
            if (board.reset):
                pass
            elif (state == HALTED_CODE):
                if (context.lingered >= context.linger):
                    memory = pmod.devices[board.device].snapshot()
                    context.states.append(sample_core(ctx, top.misa_core, memory, True))
                    return
                context.lingered += 1
            elif (boundary):
                context.boundary()
                if (context.wanted()):
                    memory = pmod.devices[board.device].snapshot()
                    context.states.append(sample_core(ctx, top.misa_core, memory, False))
                if (context.ends_here()):
                    return

            board.interrupt = pin.at(context.cycles)
            run.apply()

            context.cycles += 1
            if (context.cycles > context.max_cycles):
                context.failure = (
                    f"no halt and no further boundary after {context.max_cycles} cycles "
                    f"({context.boundaries} boundaries so far, requested {context.steps}, "
                    f"state_data={state}); the core is stuck"
                )
                return

            await self._clock(ctx, top)


    async def _clock(self, ctx: object, top: TtUmMisa) -> None:
        ctx.set(top.clk, 1)
        await ctx.delay(TOP_HALF_PERIOD)
        ctx.set(top.clk, 0)
        await ctx.delay(TOP_HALF_PERIOD)


    async def _power_up(self, ctx: object, top: TtUmMisa, board: Board) -> None:
        ctx.set(top.rst_n, 0)
        ctx.set(top.ui_in, board.ui_in() & ~(1 << board.UI_BUS_GRANTED))
        released: dict = {name: 1 for name in PmodDevice}
        ctx.set(top.uio_in, self._pin_levels(released, 0, board.settings()))
        for _ in range(POWER_UP_RESET_CYCLES):
            await self._clock(ctx, top)


    def _pin_levels(self, cs_n: dict, sck: int, sd: int) -> int:
        levels: int = sck << PmodBus.SCK_PIN
        for name, pin in PmodBus.CS_PINS.items():
            levels |= cs_n[name] << pin
        for bit, pin in enumerate(PmodBus.SD_PINS):
            levels |= ((sd >> bit) & 1) << pin
        return levels


    def _step_pmod(self, ctx: object, top: TtUmMisa, pmod: PmodBus, board: Board) -> None:
        out: int = ctx.get(top.uio_out)
        enable: int = ctx.get(top.uio_oe)

        def line(pin: int, pulled: int) -> int:
            return ((out >> pin) & 1) if ((enable >> pin) & 1) else pulled

        cs_n: dict = {name: line(pin, 1) for name, pin in PmodBus.CS_PINS.items()}
        sck: int = line(PmodBus.SCK_PIN, 0)
        sd_out: int = 0
        sd_oe: int = 0
        for bit, pin in enumerate(PmodBus.SD_PINS):
            sd_out |= ((out >> pin) & 1) << bit
            sd_oe |= ((enable >> pin) & 1) << bit

        sd_in: int = pmod.step(cs_n, sck, sd_out, sd_oe)
        if (self._context.host is not None):
            sd_in = self._context.host.step(out, enable, sd_in)
        host: int = board.host_sd()
        ctx.set(top.uio_in, self._pin_levels(cs_n, sck, sd_in if (host is None) else host))


    def run(self, image: bytes, init: CoreInit, steps: int, pin: tuple,
            memmap: MemMap, latency: MemoryLatency = None, reset_extns: int = None,
            max_cycles: int = None, record: bool = True, linger: int = 0, board: Board = None,
            images: dict = None, allow_aborts: bool = False) -> RunResult:
        if (memmap != MemMap.everything()):
            raise ValueError(
                f"{self.name}: the QSPI controller maps every address and grants every access, so "
                f"a run with any other memory map cannot be compared against misa-spec here"
            )
        if (latency is not None):
            raise ValueError(f"{self.name}: the Pmod's own protocol sets the memory latency, so a "
                             f"{latency.name} latency profile cannot apply")

        board = board or Board()
        pmod: PmodBus = PmodBus.with_images(
            {**(images or {}), board.device: image}, max_select = self.max_select(board),
            allow_aborts = allow_aborts, round_trip = self.round_trip
        )

        key: tuple = (reset_extns, None if (init is None) else astuple(init))
        fresh: bool = key not in self._cache
        if (fresh):
            self._cache[key] = self._build(init, reset_extns)
        top, simulator = self._cache[key]

        if (max_cycles is None):
            max_cycles = DEFAULT_MAX_CYCLES if (steps is None) \
                else CYCLES_PER_BOUNDARY * (steps + 2)

        host: object = None if (self.host_memory is None) else self.host_memory(board, image, pmod)
        self._context = _TopRunContext(pmod, board, steps, max_cycles, record, PinDriver(pin),
                                       linger, host)
        if (not fresh):
            simulator.reset()
        simulator.run()

        context: _TopRunContext = self._context
        if (context.error is not None):
            raise context.error
        if (context.failure):
            raise RuntimeError(f"{self.name}: {context.failure}")

        unfired: tuple = context.pin.unfired()
        if (unfired):
            raise RuntimeError(
                f"{self.name}: {unfired} never raised the pin, because the run passed through "
                f"{context.boundaries} boundaries and the pulse is anchored to one it never reached"
            )

        return RunResult(context.states, None, context.cycles, context.boundaries,
                         tuple(context.boundary_cycles), context.pin, pmod)
