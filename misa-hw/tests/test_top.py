from pytest import fixture, mark, raises

from misa_hw.grammar import CmpFlag, CntxtField, GpReg, Op
from misa_hw.qspi_controller import ReadDelay
from misa_hw.tt_um_misa import DiagView

from compare import DivergenceError, check_lengths, format_divergence, lockstep
from generators import DEFAULT_EXTNS
from memory import FixedLatency, MemMap, memmap_hole
from pmod import ALL_LINES, Phase, PmodDevice, QpiDevice, Transaction
from programs import (
    PROGRAM_BASE, RESET_VECTOR, VECTOR_TABLE_LO, alu_inst, block_image, bringup_image, cause_kind,
    cause_status, expect_finish, halt_inst, jmp_inst, load_inst, set_inst
)
from spec import SpecDriver
from state import MisaState
from target import Board, RunResult, TopRun, TopTarget


STEP_LIMIT: int = 2000
MEMTEST_STEPS: int = 300

BRINGUP: tuple = (
    ("firsttest", "FIRSTTEST_SUCCESS", STEP_LIMIT),
    ("synctest", "SYNCTEST_SUCCESS", STEP_LIMIT),
    ("mputest", "MPUTEST_SUCCESS", STEP_LIMIT),
    ("inttest", "INTTEST_NO_INTERRUPT", STEP_LIMIT),
    ("memtest", None, MEMTEST_STEPS)
)

INTTEST_PIN_STEP: int = 20

CLAIM_LIMIT: int = 256
HOLD_CYCLES: int = 300
TAKE_AT_BOUNDARY: int = 30

FLAG_ADDR: int = 0x0080
FLAG_VALUE: int = 0x42
POLL_BOUNDARY: int = 20

RESET_AFTER_BOUNDARY: int = 10
RESET_CYCLES: int = 6
RESET_SWEEP: tuple = tuple(range(150, 1800, 165))

MEMORY_STATUS_CLAIM_BIT: int = 6

DATA_READS: tuple = (0x0200, 0x8010, VECTOR_TABLE_LO - 1)
VECTOR_TABLE_READ: int = VECTOR_TABLE_LO + 4

SETTING_RUNS: tuple = (
    (ReadDelay.ONE, 0, 0),
    (ReadDelay.ONE, 2, 1),
    (ReadDelay.TWO, 3, 2),
    (ReadDelay.THREE, 1, 3),
    (ReadDelay.ZERO, 3, 0)
)


@fixture(scope = "module")
def top() -> TopTarget:
    return TopTarget()


def bit(value: int, field: CntxtField) -> int:
    return (value >> field.bit_index()) & 1


def match_trace(oracle_states: list, result: RunResult, label: str) -> None:
    check_lengths(oracle_states, result, None)
    for index, (expected, produced) in enumerate(zip(oracle_states, result.states)):
        diffs: list = expected.diff(produced)
        if (diffs):
            raise DivergenceError(f"{label}\n" + format_divergence(
                index, oracle_states[index - 1] if (index > 0) else None, expected, produced,
                diffs
            ))


@mark.parametrize("name, code, steps", BRINGUP, ids = lambda value: str(value))
def test_a_bringup_program_runs_in_lockstep_on_the_top(top: TopTarget, spec: SpecDriver,
                                                       everything: MemMap, codes: dict,
                                                       name: str, code: str, steps: int) -> None:
    states: list = lockstep(top, spec, bringup_image(name), everything, steps = steps,
                            extns = DEFAULT_EXTNS)
    if (code is not None):
        expect_finish(name, codes[code], states, codes)


def test_inttest_takes_an_interrupt_from_ui_in(top: TopTarget, spec: SpecDriver,
                                               everything: MemMap, codes: dict) -> None:
    states: list = lockstep(top, spec, bringup_image("inttest"), everything, steps = STEP_LIMIT,
                            extns = DEFAULT_EXTNS, interrupts = (INTTEST_PIN_STEP,))
    expect_finish("inttest", codes["INTTEST_SUCCESS"], states, codes)


@mark.parametrize("read_delay, tcem_preset, round_trip", SETTING_RUNS,
                  ids = lambda value: value.name if (isinstance(value, ReadDelay)) else str(value))
def test_every_memory_setting_runs_in_lockstep(spec: SpecDriver, everything: MemMap, codes: dict,
                                               read_delay: ReadDelay, tcem_preset: int,
                                               round_trip: int) -> None:
    board: Board = Board(read_delay = read_delay, tcem_preset = tcem_preset)
    states: list = lockstep(TopTarget(round_trip = round_trip), spec, bringup_image("synctest"),
                            everything, steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                            run_options = {"board": board})
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], states, codes)


@mark.parametrize("device, code", [
    (PmodDevice.RAM_A, 0b00), (PmodDevice.RAM_B, 0b01), (PmodDevice.RAM_A, 0b11)
], ids = ["ram-a", "ram-b", "ram-a-again"])
def test_each_device_select_code_reaches_its_ram(top: TopTarget, everything: MemMap, codes: dict,
                                                 device: PmodDevice, code: int) -> None:
    result: RunResult = top.run(bringup_image("synctest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = Board(device, code))

    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], result.states, codes)
    touched: set = {entry.device for entry in result.pmod.transactions()}
    assert touched == {device}, (
        f"ui_in[3:2]={code:#04b} should reach only {device} through its chip select on the "
        f"Pmod, and the run touched {sorted(touched)}"
    )


def test_the_flash_device_select_reaches_the_flash(top: TopTarget, everything: MemMap,
                                                   codes: dict) -> None:
    result: RunResult = top.run(bringup_image("firsttest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = Board(PmodDevice.FLASH))

    expect_finish("firsttest", codes["FIRSTTEST_SUCCESS"], result.states, codes)
    assert {entry.device for entry in result.pmod.transactions()} == {PmodDevice.FLASH}


def data_read_image(addrs: tuple) -> bytes:
    words: list = []
    for addr in addrs:
        words += [
            set_inst(GpReg.RA, addr >> 8), set_inst(GpReg.RB, addr & 0xFF),
            load_inst(GpReg.RC, GpReg.RA, 0)
        ]
    words.append(halt_inst())
    return block_image({PROGRAM_BASE: tuple(words)}, vectors = {RESET_VECTOR: PROGRAM_BASE})


def test_only_fetches_and_vector_table_reads_prefetch_on_the_top(top: TopTarget,
                                                                 everything: MemMap) -> None:
    result: RunResult = top.run(data_read_image(DATA_READS + (VECTOR_TABLE_READ,)), None,
                                STEP_LIMIT, (), everything, reset_extns = DEFAULT_EXTNS)
    assert result.states[-1].halted, "the data read program did not run to its halt"
    frames: list = [entry for entry in result.pmod.transactions() if (not entry.write)]

    def covering(addr: int) -> list:
        return [entry for entry in frames
                if (entry.address <= addr < entry.address + len(entry.data))]

    for addr in DATA_READS:
        assert [(entry.address, len(entry.data)) for entry in covering(addr)] == [(addr, 1)], (
            f"the LD of {addr:#06x} should be sent as one frame reading only its own byte, and "
            f"was sent as {[entry.describe() for entry in covering(addr)]}"
        )
    for addr, label in ((VECTOR_TABLE_READ, "the LD"), (RESET_VECTOR, "the reset vector read")):
        assert [(entry.address, len(entry.data)) for entry in covering(addr)] == [(addr, 2)], (
            f"{label} of {addr:#06x} is in the vector table, so it should prefetch the byte after "
            f"it, and was sent as {[entry.describe() for entry in covering(addr)]}"
        )
    assert len(covering(PROGRAM_BASE)[0].data) > 2, \
        "the first instruction fetches did not continue one burst"


class ViewChecker(Board):

    def __init__(self) -> None:
        super().__init__()
        self.checked: set = set()


    def cycle(self, run: TopRun) -> None:
        view: DiagView = DiagView(run.cycles % len(DiagView))
        shown: int = run.view(view)
        expected: int = self.expected(run, view)
        assert shown == expected, (
            f"cycle {run.cycles}: the {view.name} view shows {shown:#04x} where the design holds "
            f"{expected:#04x}"
        )
        self.checked.add(view)


    def expected(self, run: TopRun, view: DiagView) -> int:
        get: object = run.ctx.get
        core: object = run.core
        csrs: object = core.csr_reg_file
        qspi: object = run.top.qspi_controller
        cntxt: int = get(core.cntxt_data)

        if (view == DiagView.CORE_STATUS):
            return get(core.state_data) | (bit(cntxt, CntxtField.IN_SC) << 5) \
                | (bit(cntxt, CntxtField.IN_IR) << 6) | (bit(cntxt, CntxtField.PEND_IR) << 7)
        if (view == DiagView.MEMORY_STATUS):
            return get(qspi.state_data) | (get(qspi.device_select) << 4) \
                | (get(qspi.bus_claim) << 6) | (bit(cntxt, CntxtField.RING) << 7)

        word: int = {
            DiagView.CAUSE_LO: get(csrs.cause), DiagView.CAUSE_HI: get(csrs.cause),
            DiagView.PC_LO: get(core.pc), DiagView.PC_HI: get(core.pc),
            DiagView.FAULT_LO: get(csrs.fault), DiagView.FAULT_HI: get(csrs.fault)
        }[view]
        high: bool = view in (DiagView.CAUSE_HI, DiagView.PC_HI, DiagView.FAULT_HI)
        return (word >> 8) & 0xFF if (high) else word & 0xFF


def test_every_view_shows_what_the_design_holds(top: TopTarget, everything: MemMap,
                                                codes: dict) -> None:
    board: ViewChecker = ViewChecker()
    result: RunResult = top.run(bringup_image("mputest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board)

    expect_finish("mputest", codes["MPUTEST_SUCCESS"], result.states, codes)
    assert board.checked == set(DiagView)
    assert result.states[-1].csrs["fault"] != 0, \
        "mputest never faulted, so the FAULT views only ever showed zero"


class HostTakesTheBus(Board):

    def __init__(self, at: int, hold: int = HOLD_CYCLES, pokes: tuple = ()) -> None:
        super().__init__()
        self.at: int = at
        self.hold: int = hold
        self.pokes: tuple = pokes
        self.phase: str = "running"
        self.revoked: int = None
        self.claim_fell: int = None
        self.boundaries_at_fall: int = None


    def cycle(self, run: TopRun) -> None:
        if (self.phase == "running") and (run.boundaries >= self.at):
            self.granted = False
            self.revoked = run.cycles
            self.phase = "waiting"

        if (self.phase == "waiting"):
            status: int = run.view(DiagView.MEMORY_STATUS)
            if ((status >> MEMORY_STATUS_CLAIM_BIT) & 1):
                assert run.cycles - self.revoked < CLAIM_LIMIT, (
                    f"bus_claim is still high {CLAIM_LIMIT} cycles after the grant was withdrawn"
                )
                return
            self.claim_fell = run.cycles
            self.boundaries_at_fall = run.boundaries
            for device, addr, value in self.pokes:
                run.pmod.devices[device].poke(addr, value)
            self.phase = "holding"

        if (self.phase == "holding"):
            assert run.ctx.get(run.top.uio_oe) == 0, \
                f"cycle {run.cycles}: the design drove a uio pin while the host owned the bus"
            assert not run.pmod.busy()
            assert run.boundaries <= self.boundaries_at_fall + 1, (
                f"the core retired {run.boundaries - self.boundaries_at_fall} instructions after "
                f"it lost the bus"
            )
            if (run.cycles - self.claim_fell >= self.hold):
                self.granted = True
                self.phase = "done"


def test_taking_the_bus_away_is_invisible_to_the_program(top: TopTarget, spec: SpecDriver,
                                                         everything: MemMap,
                                                         codes: dict) -> None:
    board: HostTakesTheBus = HostTakesTheBus(TAKE_AT_BOUNDARY)
    states: list = lockstep(top, spec, bringup_image("synctest"), everything,
                            steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                            run_options = {"board": board})

    assert board.phase == "done", f"the host never got the bus back (it ended {board.phase})"
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], states, codes)


class HostDrivesTheDataLines(HostTakesTheBus):

    def __init__(self, at: int) -> None:
        super().__init__(at)
        self.latched: set = set()


    def host_sd(self) -> int:
        if (self.phase == "holding"):
            return self.settings() ^ ALL_LINES
        return super().host_sd()


    def cycle(self, run: TopRun) -> None:
        super().cycle(run)
        self.latched.add(run.ctx.get(run.top.settings))


def test_the_settings_ignore_the_data_lines_outside_reset(top: TopTarget, spec: SpecDriver,
                                                         everything: MemMap, codes: dict) -> None:
    board: HostDrivesTheDataLines = HostDrivesTheDataLines(TAKE_AT_BOUNDARY)
    states: list = lockstep(top, spec, bringup_image("synctest"), everything,
                            steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                            run_options = {"board": board})

    assert board.phase == "done", f"the host never got the bus back (it ended {board.phase})"
    assert board.latched == {board.settings()}, (
        f"the settings latched at power-up were {board.settings():#06b}, and the run saw "
        f"{sorted(board.latched)} after the host drove {board.settings() ^ ALL_LINES:#06b} on the "
        f"data lines while it held the bus"
    )
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], states, codes)


def flag_poll_image() -> bytes:
    loop: int = PROGRAM_BASE + 8
    words: tuple = (
        set_inst(GpReg.RA, FLAG_ADDR >> 8),
        set_inst(GpReg.RB, FLAG_ADDR & 0xFF),
        set_inst(GpReg.RD, loop >> 8),
        set_inst(GpReg.RE, loop & 0xFF),
        load_inst(GpReg.RC, GpReg.RA, 0),
        alu_inst(Op.OR, GpReg.RC, GpReg.RC, GpReg.R0),
        jmp_inst(CmpFlag.EQUAL, GpReg.RD, GpReg.RE),
        halt_inst(GpReg.RC)
    )
    return block_image({PROGRAM_BASE: words}, vectors = {RESET_VECTOR: PROGRAM_BASE})


def test_the_host_can_patch_memory_while_it_holds_the_bus(top: TopTarget,
                                                          everything: MemMap) -> None:
    board: HostTakesTheBus = HostTakesTheBus(
        POLL_BOUNDARY, hold = 40, pokes = ((PmodDevice.RAM_A, FLAG_ADDR, FLAG_VALUE),)
    )
    result: RunResult = top.run(flag_poll_image(), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board)

    assert board.phase == "done"
    final: MisaState = result.states[-1]
    assert final.halted and (cause_status(final.csrs["cause"]) == FLAG_VALUE), (
        f"the program should halt with the flag the host wrote ({FLAG_VALUE:#04x}); it ended "
        f"{'halted' if (final.halted) else 'running'} with cause={final.csrs['cause']:#06x}"
    )
    assert cause_kind(final.csrs["cause"]) == cause_kind(0x0001)


class PinTrace(Board):

    def __init__(self) -> None:
        super().__init__()
        self.trace: list = []
        self.since: int = 0


    def record(self, run: TopRun) -> None:
        shown: int = run.view((run.cycles - self.since) % len(DiagView))
        enabled: int = run.ctx.get(run.top.uio_oe)
        self.trace.append((enabled, run.ctx.get(run.top.uio_out) & enabled, shown))


    def cycle(self, run: TopRun) -> None:
        self.record(run)


class HostResetsTheDesign(PinTrace):

    def __init__(self, phase: Phase = None, at: int = None, release_bus: bool = False) -> None:
        super().__init__()
        self.during: Phase = phase
        self.at: int = at
        self.release_bus: bool = release_bus
        self.phase: str = "running"
        self.started: int = None
        self.interrupted: Transaction = None
        self.image: bytes = None


    def cycle(self, run: TopRun) -> None:
        ram: QpiDevice = run.pmod.devices[self.device]
        if (self.phase == "done"):
            self.record(run)
        elif (self.phase == "running"):
            if (self.at is not None):
                due: bool = run.cycles >= self.at
            else:
                due = (run.boundaries >= RESET_AFTER_BOUNDARY) and (ram.phase == self.during)
            if (due):
                self.reset = True
                self.granted = not self.release_bus
                self.started = run.cycles
                self.interrupted = ram.current
                self.phase = "resetting"
        elif (self.phase == "resetting") and (run.cycles - self.started >= RESET_CYCLES):
            self.reset = False
            self.granted = True
            self.image = ram.snapshot()
            run.restart()
            self.since = run.cycles
            self.phase = "done"
            self.record(run)


class HostResetsWithNewSettings(HostResetsTheDesign):

    def __init__(self, at: int, read_delay: ReadDelay, tcem_preset: int) -> None:
        super().__init__(at = at)
        self.next_settings: tuple = (read_delay, tcem_preset)
        self.latched: list = []


    def cycle(self, run: TopRun) -> None:
        super().cycle(run)
        if (self.phase == "resetting"):
            self.read_delay, self.tcem_preset = self.next_settings
        self.latched.append((self.phase, run.ctx.get(run.top.settings)))


def test_a_reset_latches_the_settings_the_host_drives(top: TopTarget, spec: SpecDriver,
                                                      everything: MemMap, codes: dict) -> None:
    board: HostResetsWithNewSettings = HostResetsWithNewSettings(RESET_SWEEP[0], ReadDelay.ZERO, 0)
    before: int = board.settings()
    result: RunResult = top.run(bringup_image("synctest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board, allow_aborts = True)

    assert board.phase == "done", "synctest halted before the reset"
    after: int = board.settings()
    assert before != after
    assert {value for phase, value in board.latched if (phase == "running")} == {before}
    assert {value for phase, value in board.latched if (phase == "done")} == {after}, (
        f"after a reset with {after:#06b} on the data lines, the run saw "
        f"{sorted({value for phase, value in board.latched if (phase == 'done')})} latched"
    )
    oracle_states: list = spec.q0(board.image, everything, DEFAULT_EXTNS, steps = STEP_LIMIT,
                                  trace = True)
    match_trace(oracle_states, result, "after a reset that changed the memory settings")
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], result.states, codes)


@mark.parametrize("during", [Phase.WRITE, Phase.READ], ids = lambda phase: str(phase))
def test_a_reset_mid_transaction_restarts_the_program(top: TopTarget, spec: SpecDriver,
                                                      everything: MemMap, codes: dict,
                                                      during: Phase) -> None:
    board: HostResetsTheDesign = HostResetsTheDesign(during)
    result: RunResult = top.run(bringup_image("synctest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board, allow_aborts = True)

    assert board.phase == "done", "the run never reached a transaction to reset in the middle of"
    assert board.interrupted.end is not None, "the interrupted transaction was never closed"
    oracle_states: list = spec.q0(board.image, everything, DEFAULT_EXTNS, steps = STEP_LIMIT,
                                  trace = True)
    match_trace(oracle_states, result, f"after a reset during a {during} phase")
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], result.states, codes)


@mark.parametrize("name, at", [
    (name, at) for name in ("synctest", "mputest") for at in RESET_SWEEP
], ids = lambda value: str(value))
def test_a_reset_at_any_cycle_restarts_the_program(top: TopTarget, spec: SpecDriver,
                                                   everything: MemMap, name: str,
                                                   at: int) -> None:
    board: HostResetsTheDesign = HostResetsTheDesign(at = at)
    result: RunResult = top.run(bringup_image(name), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board, allow_aborts = True)

    assert board.phase == "done", f"{name} halted before cycle {at}, so it was never reset"
    oracle_states: list = spec.q0(board.image, everything, DEFAULT_EXTNS, steps = STEP_LIMIT,
                                  trace = True)
    match_trace(oracle_states, result, f"after a reset of {name} at cycle {at}")


@mark.parametrize("name, at", [
    (name, at) for name in ("synctest", "mputest") for at in RESET_SWEEP
], ids = lambda value: str(value))
def test_after_a_reset_the_pins_behave_as_after_power_up(top: TopTarget, everything: MemMap,
                                                         name: str, at: int) -> None:
    reset: HostResetsTheDesign = HostResetsTheDesign(at = at, release_bus = True)
    top.run(bringup_image(name), None, STEP_LIMIT, (), everything, reset_extns = DEFAULT_EXTNS,
            board = reset, allow_aborts = True)
    assert reset.phase == "done", f"{name} halted before cycle {at}, so it was never reset"

    fresh: PinTrace = PinTrace()
    top.run(reset.image, None, STEP_LIMIT, (), everything, reset_extns = DEFAULT_EXTNS,
            board = fresh)

    for cycle, (after_reset, after_power_up) in enumerate(zip(reset.trace, fresh.trace)):
        assert after_reset == after_power_up, (
            f"{cycle} cycles after a reset at cycle {at}, the pins (uio_oe, driven uio_out, "
            f"uo_out) were {after_reset}, where after power-up they were {after_power_up}; some "
            f"state that decides what the design does next was not reset"
        )
    assert len(reset.trace) == len(fresh.trace)


def test_the_top_refuses_what_its_controller_cannot_honour(top: TopTarget) -> None:
    image: bytes = bringup_image("firsttest")
    with raises(ValueError, match = "maps every address"):
        top.run(image, None, 10, (), memmap_hole(0x0000, 0x00FF), reset_extns = DEFAULT_EXTNS)
    with raises(ValueError, match = "sets the memory latency"):
        top.run(image, None, 10, (), MemMap.everything(), FixedLatency(1),
                reset_extns = DEFAULT_EXTNS)
