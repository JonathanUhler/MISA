from dataclasses import replace

from pytest import fixture, mark, raises

from misa_hw.grammar import CmpFlag, CntxtField, GpReg, Op
from misa_hw.misa_core import CORE_STATE_CODES, CoreState
from misa_hw.qspi_controller import ReadDelay
from misa_hw.tt_um_misa import DiagView

from compare import DivergenceError, check_lengths, format_divergence, lockstep
from generators import DEFAULT_EXTNS
from memory import FixedLatency, MemMap, memmap_hole
from pmod import ALL_LINES, PSRAM_PAGE_SIZE, Phase, PmodDevice, QpiDevice, Transaction, read_span
from programs import (
    INTTEST_PIN_STEP, PROGRAM_BASE, RESET_VECTOR, VECTOR_TABLE_LO, addr_of, alu_inst, block_image,
    bringup_image, cause_kind, cause_status, expect_finish, halt_inst, instruction, jmp_inst,
    jri_to, load_inst, set_inst, store_inst
)
from spec import SpecDriver
from state import MisaState
from target import Board, IntPulse, RunResult, TopRun, TopTarget, sample_core


STEP_LIMIT: int = 2000
MEMTEST_STEPS: int = 300

BRINGUP: tuple = (
    ("firsttest", "FIRSTTEST_SUCCESS", STEP_LIMIT),
    ("synctest", "SYNCTEST_SUCCESS", STEP_LIMIT),
    ("mputest", "MPUTEST_SUCCESS", STEP_LIMIT),
    ("inttest", "INTTEST_NO_INTERRUPT", STEP_LIMIT),
    ("memtest", None, MEMTEST_STEPS)
)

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

# Preset 0 never keeps a burst open long enough to buffer the instruction after a store.
STORE_AHEAD_SETTINGS: tuple = tuple(
    (delay, preset) for delay in (ReadDelay.ZERO, ReadDelay.ONE, ReadDelay.THREE) for preset in (1, 3)
)
STORE_AHEAD_VALUE: int = 0x5A

PAGE_EDGE: int = PROGRAM_BASE + PSRAM_PAGE_SIZE
EDGE_HOPS: tuple = (
    (PAGE_EDGE - 8, CmpFlag.ALWAYS, PAGE_EDGE + 2),
    (PAGE_EDGE + 2, CmpFlag.ALWAYS, PAGE_EDGE - 4),
    (PAGE_EDGE - 4, CmpFlag.ALWAYS, PAGE_EDGE - 2),
    (PAGE_EDGE - 2, CmpFlag.EQUAL, PAGE_EDGE - 0x80),
    (PAGE_EDGE, CmpFlag.ALWAYS, PAGE_EDGE - 6),
    (PAGE_EDGE - 6, CmpFlag.ALWAYS, PAGE_EDGE + 6)
)
EDGE_PATH: tuple = (PAGE_EDGE - 8, PAGE_EDGE + 2, PAGE_EDGE - 4, PAGE_EDGE - 2, PAGE_EDGE,
                    PAGE_EDGE - 6, PAGE_EDGE + 6)

STATE_NAMES: dict = {code: state.name for state, code in CORE_STATE_CODES.items()}
FETCH_LO_CODE: int = CORE_STATE_CODES[CoreState.FETCH_LO]
PAUSED_CODE: int = CORE_STATE_CODES[CoreState.PAUSED]
HALTING_CODES: frozenset = frozenset(
    CORE_STATE_CODES[state] for state in (CoreState.EXECUTE_HALT, CoreState.HALTED)
)

PAUSE_SYNC_CYCLES: int = 2
PARK_LIMIT: int = 256
PAUSE_HOLD: int = 24
PAUSE_BOUNDARIES: tuple = (0, 1, 2, 9, 23, 40, 41, 60, 74)
INTERRUPT_HOLD: int = 400
PIN_AFTER_PARK: int = 200
RAISE_AFTER_BOUNDARY: int = 5
HALT_LINGER: int = 64

RAISE_STATES: tuple = (
    *(("synctest", state, ()) for state in (
        CoreState.VECTOR_LO, CoreState.VECTOR_HI, CoreState.TRAP_LINK, CoreState.TRAP_ENTER,
        CoreState.FETCH_LO, CoreState.FETCH_HI, CoreState.DECODE, CoreState.EXECUTE_ALU,
        CoreState.EXECUTE_SET, CoreState.EXECUTE_LD_STK, CoreState.EXECUTE_ST_STK,
        CoreState.EXECUTE_RSR_HI, CoreState.EXECUTE_RSR_LO, CoreState.EXECUTE_BRANCH,
        CoreState.EXECUTE_JMP_CSR
    )),
    *(("mputest", state, ()) for state in (
        CoreState.VECTOR_LO, CoreState.TRAP_ENTER, CoreState.EXECUTE_LD, CoreState.EXECUTE_ST_DATA,
        CoreState.EXECUTE_ST, CoreState.EXECUTE_WSR
    )),
    *(("inttest", state, (INTTEST_PIN_STEP,)) for state in (
        CoreState.EXECUTE_RETIR_HI, CoreState.EXECUTE_RETIR_LO
    ))
)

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


def edge_hop_image() -> bytes:
    start: tuple = (set_inst(GpReg.RA, EDGE_PATH[0] >> 8), set_inst(GpReg.RB, EDGE_PATH[0] & 0xFF),
                    jmp_inst(CmpFlag.ALWAYS, GpReg.RA, GpReg.RB))
    blocks: dict = {PROGRAM_BASE: start}
    for at, cmp_flag, target in EDGE_HOPS:
        blocks[at] = (jri_to(cmp_flag, at, target),)
    return block_image(blocks, vectors = {RESET_VECTOR: PROGRAM_BASE})


@mark.parametrize("read_delay, tcem_preset, round_trip", SETTING_RUNS,
                  ids = lambda value: value.name if (isinstance(value, ReadDelay)) else str(value))
def test_a_jri_across_a_page_boundary_reopens_the_burst(spec: SpecDriver, everything: MemMap,
                                                        read_delay: ReadDelay, tcem_preset: int,
                                                        round_trip: int) -> None:
    board: Board = Board(read_delay = read_delay, tcem_preset = tcem_preset)
    states: list = lockstep(TopTarget(round_trip = round_trip), spec, edge_hop_image(), everything,
                            steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                            run_options = {"board": board})

    visited: tuple = tuple(state.pc for state in states[3:-1])
    assert visited == EDGE_PATH and states[-1].halted, (
        f"the hops around the page boundary at {PAGE_EDGE:#06x} should visit "
        f"{[hex(addr) for addr in EDGE_PATH]} and halt, and visited "
        f"{[hex(addr) for addr in visited]}"
    )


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
        assert [(entry.address, len(entry.data)) for entry in covering(addr)] == \
            [read_span(addr, 1)], (
            f"the LD of {addr:#06x} should be sent as one frame reading no further than its own "
            f"byte, and was sent as {[entry.describe() for entry in covering(addr)]}"
        )
    for addr, label in ((VECTOR_TABLE_READ, "the LD"), (RESET_VECTOR, "the reset vector read")):
        assert [(entry.address, len(entry.data)) for entry in covering(addr)] == \
            [read_span(addr, 2)], (
            f"{label} of {addr:#06x} is in the vector table, so it should prefetch the byte after "
            f"it, and was sent as {[entry.describe() for entry in covering(addr)]}"
        )
    assert len(covering(PROGRAM_BASE)[0].data) > 2, \
        "the first instruction fetches did not continue one burst"


def store_ahead_image(ahead: int, high: bool, after_load: bool, lead: int) -> bytes:
    head: tuple = tuple(set_inst(GpReg.RU, index) for index in range(lead))
    target: int = len(head) + 4 + int(after_load) + ahead - 1
    addr: int = addr_of(target) + int(high)
    value: int = STORE_AHEAD_VALUE if (high) else (instruction(Op.SET, GpReg.RF) & 0xFF)
    words: tuple = head + (
        set_inst(GpReg.RB, addr >> 8), set_inst(GpReg.RC, addr & 0xFF), set_inst(GpReg.RD, value)
    ) + ((load_inst(GpReg.RV, GpReg.RB, 0),) if (after_load) else ()) + (
        store_inst(GpReg.RD, GpReg.RB, 0),
    ) + tuple(set_inst(GpReg.RU, index) for index in range(ahead - 1)) + (
        set_inst(GpReg.RE, 0x11), set_inst(GpReg.RF, 0x22), halt_inst()
    )
    return block_image({PROGRAM_BASE: words}, vectors = {RESET_VECTOR: PROGRAM_BASE})


@mark.parametrize("read_delay, tcem_preset", STORE_AHEAD_SETTINGS,
                  ids = lambda value: value.name if (isinstance(value, ReadDelay)) else str(value))
@mark.parametrize("ahead", (1, 2))
@mark.parametrize("high", (False, True), ids = ("low", "high"))
@mark.parametrize("after_load", (False, True), ids = ("st", "ld-st"))
@mark.parametrize("lead", (0, 1))
def test_a_store_over_the_next_instructions_runs_what_it_stored(
    spec: SpecDriver, everything: MemMap, read_delay: ReadDelay, tcem_preset: int, ahead: int,
    high: bool, after_load: bool, lead: int
) -> None:
    board: Board = Board(read_delay = read_delay, tcem_preset = tcem_preset)
    lockstep(TopTarget(round_trip = read_delay.cycles()), spec,
             store_ahead_image(ahead, high, after_load, lead), everything, extns = DEFAULT_EXTNS,
             run_options = {"board": board})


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


class HostPauses(Board):

    def __init__(self, at: tuple, hold: int = PAUSE_HOLD, state: CoreState = None,
                 step: bool = False, take_bus: bool = False, pokes: tuple = ()) -> None:
        super().__init__()
        self.due: list = list(at)
        self.hold: int = hold
        self.state: CoreState = state
        self.step: bool = step
        self.take_bus: bool = take_bus
        self.pokes: tuple = pokes
        self.phase: str = "running"
        self.parks: list = []
        self.previous: tuple = None
        self.raised: int = None
        self.raised_boundaries: int = None
        self.parked: tuple = None
        self.parked_cycle: int = None
        self.quiet: int = None
        if (self.due) and (self.due[0] == 0):
            self.due.pop(0)
            self.raise_pause(0, 0)
        self.levels: list = [int(self.paused)] * PAUSE_SYNC_CYCLES


    def raise_pause(self, cycle: int, boundaries: int) -> None:
        self.paused = True
        self.raised = cycle
        self.raised_boundaries = boundaries
        self.phase = "raised"


    def sample(self, run: TopRun) -> MisaState:
        return sample_core(run.ctx, run.core, run.pmod.devices[self.device].snapshot(), False)


    def check_cycle(self, run: TopRun, state: int, seen: int) -> None:
        get: object = run.ctx.get
        assert seen == self.levels[-PAUSE_SYNC_CYCLES], (
            f"cycle {run.cycles}: the core sees pause={seen}, where ui_in[7] was "
            f"{self.levels[-PAUSE_SYNC_CYCLES]} {PAUSE_SYNC_CYCLES} cycles ago"
        )
        if (self.previous is not None):
            last_state, last_busy, last_seen = self.previous
            parks: bool = bool(last_seen) and (
                ((last_state == FETCH_LO_CODE) and (not last_busy)) or (last_state == PAUSED_CODE)
            )
            assert (state == PAUSED_CODE) == parks, (
                f"cycle {run.cycles}: the core went from {STATE_NAMES[last_state]} (fetch_busy="
                f"{last_busy}, pause={last_seen}) to {STATE_NAMES[state]}; it parks from the first "
                f"cycle of FETCH_LO and stays parked exactly while it sees pause"
            )
        if (state == PAUSED_CODE):
            assert not get(run.core.mem_request), \
                f"cycle {run.cycles}: the core requested memory while paused"
            assert not get(run.core.boundary_data), \
                f"cycle {run.cycles}: the core passed a boundary while paused"
        self.previous = (state, get(run.core.fetch_busy), seen)


    def cycle(self, run: TopRun) -> None:
        state: int = run.ctx.get(run.core.state_data)
        seen: int = run.ctx.get(run.core.pause)
        self.check_cycle(run, state, seen)

        if (self.phase == "running") and (self.due) and (run.boundaries >= self.due[0]) \
                and ((self.state is None) or (state == CORE_STATE_CODES[self.state])):
            self.due.pop(0)
            self.raise_pause(run.cycles, run.boundaries)
        elif (self.phase == "raised"):
            self.await_park(run, state)
        elif (self.phase == "parked"):
            self.hold_bus(run)
        elif (self.phase == "resuming"):
            self.await_resume(run, state, seen)

        self.levels.append(int(self.paused))


    def await_park(self, run: TopRun, state: int) -> None:
        if (state in HALTING_CODES):
            self.phase = "halted"
            return
        if (state != PAUSED_CODE):
            assert run.cycles - self.raised < PARK_LIMIT, \
                f"the core has not parked {PARK_LIMIT} cycles after pause was raised"
            return

        passed: int = run.boundaries - self.raised_boundaries
        assert passed <= 1, \
            f"the core passed {passed} boundaries between pause being raised and parking"
        if (self.step) and (self.parks):
            assert passed == 1, f"a single step passed {passed} boundaries"
        self.parked = (run.boundaries, self.sample(run))
        self.parked_cycle = run.cycles
        self.quiet = None
        self.granted = not self.take_bus
        self.phase = "parked"


    def hold_bus(self, run: TopRun) -> None:
        if (self.quiet is None):
            if (self.take_bus):
                claimed: int = (run.view(DiagView.MEMORY_STATUS) >> MEMORY_STATUS_CLAIM_BIT) & 1
                assert claimed or (run.ctx.get(run.top.uio_oe) == 0)
                if (claimed):
                    assert run.cycles - self.parked_cycle < CLAIM_LIMIT, (
                        f"bus_claim is still high {CLAIM_LIMIT} cycles after the paused core's "
                        f"grant was withdrawn"
                    )
                    return
                for device, addr, value in self.pokes:
                    run.pmod.devices[device].poke(addr, value)
            elif (run.pmod.busy()):
                return
            self.quiet = run.cycles

        assert not run.pmod.busy(), \
            f"cycle {run.cycles}: the paused core's controller reopened a burst"
        if (self.take_bus):
            assert run.ctx.get(run.top.uio_oe) == 0, \
                f"cycle {run.cycles}: the design drove a uio pin while the host owned the bus"
        if (run.cycles - self.quiet >= self.hold):
            self.granted = True
            self.paused = False
            self.phase = "resuming"


    def await_resume(self, run: TopRun, state: int, seen: int) -> None:
        if (state == PAUSED_CODE):
            if (not seen):
                self.record_park(run)
            return
        if (self.step):
            self.raise_pause(run.cycles, run.boundaries)
        else:
            self.phase = "running"


    def record_park(self, run: TopRun) -> None:
        boundaries, parked = self.parked
        resumed: MisaState = self.sample(run)
        pend: int = CntxtField.PEND_IR
        frozen: MisaState = replace(parked, csrs = {
            **parked.csrs,
            "cntxt": (parked.csrs["cntxt"] & ~pend) | (resumed.csrs["cntxt"] & pend)
        })
        diffs: list = frozen.diff(resumed, ignore = ("memory",))
        assert not diffs, f"the paused core changed {diffs}, where only CNTXT.PendIr may change"
        assert (resumed.csrs["cntxt"] & pend) or not (parked.csrs["cntxt"] & pend), \
            "the paused core dropped a pending interrupt"
        assert run.boundaries == boundaries
        self.parks.append((boundaries, parked, resumed))


def check_parks(board: HostPauses, oracle_states: list, count: int) -> None:
    assert len(board.parks) == count, \
        f"the core parked {len(board.parks)} times, where the host paused it {count} times"
    for index, parked, resumed in board.parks:
        diffs: list = oracle_states[index].diff(resumed)
        if (diffs):
            raise DivergenceError(
                f"resuming from a pause at boundary {index}\n" + format_divergence(
                    index, oracle_states[index - 1] if (index > 0) else None,
                    oracle_states[index], resumed, diffs
                )
            )


@mark.parametrize("name, take_bus", [
    (name, take_bus) for name in ("synctest", "mputest") for take_bus in (False, True)
], ids = lambda value: str(value))
def test_pausing_at_a_spread_of_boundaries_is_invisible_to_the_program(
        top: TopTarget, spec: SpecDriver, everything: MemMap, name: str, take_bus: bool) -> None:
    board: HostPauses = HostPauses(PAUSE_BOUNDARIES, take_bus = take_bus)
    oracle_states: list = lockstep(top, spec, bringup_image(name), everything, steps = STEP_LIMIT,
                                   extns = DEFAULT_EXTNS, run_options = {"board": board})
    check_parks(board, oracle_states, len(PAUSE_BOUNDARIES))
    assert board.parks[0][0] == 0, "a pause held through reset should park before instruction 1"


@mark.parametrize("name, state, interrupts", RAISE_STATES,
                  ids = lambda value: value.name if (isinstance(value, CoreState)) else str(value))
def test_a_pause_raised_in_any_state_parks_at_the_next_boundary(top: TopTarget, spec: SpecDriver,
                                                                everything: MemMap, name: str,
                                                                state: CoreState,
                                                                interrupts: tuple) -> None:
    board: HostPauses = HostPauses((RAISE_AFTER_BOUNDARY,), state = state)
    oracle_states: list = lockstep(top, spec, bringup_image(name), everything, steps = STEP_LIMIT,
                                   extns = DEFAULT_EXTNS, interrupts = interrupts,
                                   run_options = {"board": board})
    check_parks(board, oracle_states, 1)


def test_every_state_a_pause_can_be_raised_in_is_covered() -> None:
    raised: set = {state for _, state, _ in RAISE_STATES}
    assert raised == set(CoreState) - {CoreState.EXECUTE_HALT, CoreState.HALTED,
                                       CoreState.PAUSED}


@mark.parametrize("after", [0, PIN_AFTER_PARK], ids = ["pending-at-park", "edge-while-paused"])
def test_a_pause_parks_ahead_of_an_interrupt_and_takes_it_on_resume(top: TopTarget,
                                                                    spec: SpecDriver,
                                                                    everything: MemMap,
                                                                    codes: dict,
                                                                    after: int) -> None:
    board: HostPauses = HostPauses((INTTEST_PIN_STEP,), hold = INTERRUPT_HOLD)
    oracle_states: list = lockstep(top, spec, bringup_image("inttest"), everything,
                                   steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                                   interrupts = (INTTEST_PIN_STEP,),
                                   pin = (IntPulse(INTTEST_PIN_STEP - 1, after),),
                                   run_options = {"board": board})
    check_parks(board, oracle_states, 1)
    index, parked, resumed = board.parks[0]
    assert index == INTTEST_PIN_STEP
    assert bit(parked.csrs["cntxt"], CntxtField.PEND_IR) == int(after == 0), (
        "the pin edge should have landed before the park" if (after == 0)
        else "the pin edge should have landed while the core was paused"
    )
    assert bit(resumed.csrs["cntxt"], CntxtField.PEND_IR) == 1
    expect_finish("inttest", codes["INTTEST_SUCCESS"], oracle_states, codes)


def test_single_stepping_with_pause_retires_one_instruction_per_release(top: TopTarget,
                                                                        spec: SpecDriver,
                                                                        everything: MemMap,
                                                                        codes: dict) -> None:
    board: HostPauses = HostPauses((0,), step = True)
    oracle_states: list = lockstep(top, spec, bringup_image("synctest"), everything,
                                   steps = STEP_LIMIT, extns = DEFAULT_EXTNS,
                                   run_options = {"board": board})
    check_parks(board, oracle_states, len(oracle_states) - 1)
    assert [index for index, _, _ in board.parks] == list(range(len(board.parks)))
    assert board.phase == "halted"
    expect_finish("synctest", codes["SYNCTEST_SUCCESS"], oracle_states, codes)


class PausesAHaltingCore(Board):

    def __init__(self) -> None:
        super().__init__()
        self.states: set = set()


    def cycle(self, run: TopRun) -> None:
        state: int = run.ctx.get(run.core.state_data)
        if (state in HALTING_CODES):
            self.paused = True
        if (self.paused):
            self.states.add(state)


def test_a_halted_core_ignores_pause(top: TopTarget, everything: MemMap, codes: dict) -> None:
    board: PausesAHaltingCore = PausesAHaltingCore()
    result: RunResult = top.run(bringup_image("firsttest"), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board, linger = HALT_LINGER)

    expect_finish("firsttest", codes["FIRSTTEST_SUCCESS"], result.states, codes)
    assert board.states == HALTING_CODES, (
        f"pause was raised as the core halted, and the core then passed through "
        f"{sorted(STATE_NAMES[state] for state in board.states)} rather than staying halted"
    )


def test_the_host_can_patch_memory_while_the_core_is_paused(top: TopTarget,
                                                            everything: MemMap) -> None:
    board: HostPauses = HostPauses(
        (POLL_BOUNDARY,), take_bus = True, pokes = ((PmodDevice.RAM_A, FLAG_ADDR, FLAG_VALUE),)
    )
    result: RunResult = top.run(flag_poll_image(), None, STEP_LIMIT, (), everything,
                                reset_extns = DEFAULT_EXTNS, board = board)

    assert len(board.parks) == 1
    final: MisaState = result.states[-1]
    assert final.halted and (cause_status(final.csrs["cause"]) == FLAG_VALUE), (
        f"the program should halt with the flag the host wrote ({FLAG_VALUE:#04x}); it ended "
        f"{'halted' if (final.halted) else 'running'} with cause={final.csrs['cause']:#06x}"
    )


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
