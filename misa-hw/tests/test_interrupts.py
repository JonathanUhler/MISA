from dataclasses import dataclass, field, replace

from pytest import MarkDecorator, mark, raises

from misa_hw.grammar import AccessKind, CmpFlag, CntxtField, CsrReg, Extn, FaultKind, GpReg, Op

from compare import Directed, EVERYTHING, expect_fault, handler_entries, handler_index
from generators import (
    DEFAULT_EXTNS, HANDLER_BASE, ILLEGAL_WORD, INTERRUPTS_ENABLED, INTERRUPT_BASE, POP_OFFSET,
    PUSH_OFFSET, STACK_PAIR, STACK_RESET, SYSCALL_BASE, USER_MODE, USER_PAGE_REGION,
    directed_image
)
from memory import FixedLatency, MemMap, MemoryLatency, ZeroLatency, memmap_with
from programs import (
    FAULT_VECTOR, INTERRUPT_VECTOR, PAGE_SIZE, PROGRAM_BASE, RESET_VECTOR, addr_of, alu_inst,
    bringup_image, cause_word, csr_write_words, expect_finish, flags_word, halt_inst, jal_inst,
    jmp_csr_inst, jmp_inst, load_inst, rrc_inst, rsr_inst, set_inst, store_inst, syscall_inst,
    wsr_inst
)
from spec import SpecDriver
from state import MisaState, cntxt_merge
from target import (
    INT_PIN_FIRST, INT_PIN_LEAD, IntPulse, RunResult, Target, pin_for_step, pin_schedule
)


pytestmark: MarkDecorator = mark.subset

NO_INTERRUPT: int = DEFAULT_EXTNS & ~Extn.INTERRUPT

SECOND_BASE: int = PROGRAM_BASE + PAGE_SIZE

HELD_CYCLES: int = 1 << 16

RESET_HOLD: int = 4

HALT_LINGER: int = 64

HANDLER_MARK: int = 0x5A
CAUSE_MARK: int = cause_word(FaultKind.ILLEGAL, 0xA5)
SCRATCH_HIGH: int = 0xAB
SCRATCH_LOW: int = 0xCD
SCRATCH_FLAGS: int = flags_word(z = 0, c = 1, n = 0, v = 1)             # 0xab + 0xcd

SCRATCH_HANDLER: tuple = (
    alu_inst(Op.XOR, GpReg.RSCRATCH0, GpReg.RSCRATCH0, GpReg.RSCRATCH0),
    set_inst(GpReg.RSCRATCH1, HANDLER_MARK),
    jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RETIR)
)

MARKING_HANDLER: tuple = (
    set_inst(GpReg.RSCRATCH0, HANDLER_MARK),
    store_inst(GpReg.RSCRATCH0, STACK_PAIR, PUSH_OFFSET),
    load_inst(GpReg.RSCRATCH1, STACK_PAIR, POP_OFFSET),
    jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RETIR)
)

READ_CAUSE_AND_HALT: tuple = (
    rsr_inst(CsrReg.CAUSE, GpReg.RU, GpReg.RV), halt_inst(GpReg.RV)
)

ENABLE_INTERRUPTS: tuple = csr_write_words(CsrReg.CNTXT, INTERRUPTS_ENABLED)
ENABLED: int = len(ENABLE_INTERRUPTS)


@dataclass(frozen = True)
class PinProgram:

    name: str
    purpose: str
    words: tuple
    steps: int
    handler: tuple = SCRATCH_HANDLER
    blocks: dict = None
    memmap: MemMap = field(default_factory = MemMap.everything)
    extns: int = DEFAULT_EXTNS
    enabled_at: int = ENABLED


    def image(self) -> bytes:
        blocks: dict = {INTERRUPT_BASE: self.handler}
        blocks.update(self.blocks or {})
        return directed_image(self.words, blocks = blocks)


    def limit(self, taken: int = 1) -> int:
        return self.steps + taken * (len(self.handler) + 1) + 1


    def lands(self, step: int) -> int:
        return max(step, self.enabled_at)


def enabled(name: str, purpose: str, body: tuple, steps: int, **options: object) -> PinProgram:
    return PinProgram(name, purpose, words = ENABLE_INTERRUPTS + body, steps = ENABLED + steps,
                      **options)


CALIBRATION_WORDS: tuple = \
    tuple(set_inst(GpReg.RA, value) for value in range(1, 9)) + (halt_inst(GpReg.RA),)

CALIBRATION: PinProgram = PinProgram(
    "calibration", "eight identical register writes, so every instruction costs the same",
    words = CALIBRATION_WORDS, steps = len(CALIBRATION_WORDS), enabled_at = None
)

COUNTING: PinProgram = enabled(
    "counting", "the calibration program with interrupts enabled first",
    CALIBRATION_WORDS, len(CALIBRATION_WORDS)
)

STRAIGHT: PinProgram = enabled(
    "straight", "arithmetic whose flags are live across the interrupt",
    (
        set_inst(GpReg.RA, 0xFF),
        set_inst(GpReg.RB, 0x01),
        alu_inst(Op.ADD, GpReg.RC, GpReg.RA, GpReg.RB),
        alu_inst(Op.SUB, GpReg.RD, GpReg.RA, GpReg.RB),
        rrc_inst(GpReg.RE, GpReg.RA),
        alu_inst(Op.ADC, GpReg.RF, GpReg.RA, GpReg.RB),
        halt_inst(GpReg.RC)
    ),
    7
)

STACK: PinProgram = enabled(
    "stack", "a stack discipline the handler takes part in",
    csr_write_words(CsrReg.SADDR, STACK_RESET) + (
        set_inst(GpReg.RA, 0x11),
        store_inst(GpReg.RA, STACK_PAIR, PUSH_OFFSET),
        set_inst(GpReg.RA, 0x22),
        store_inst(GpReg.RA, STACK_PAIR, PUSH_OFFSET),
        load_inst(GpReg.RB, STACK_PAIR, POP_OFFSET),
        load_inst(GpReg.RC, STACK_PAIR, POP_OFFSET),
        halt_inst(GpReg.RB)
    ),
    10,
    handler = MARKING_HANDLER
)

SYSCALL: PinProgram = enabled(
    "syscall", "a system call, so three of its boundaries are inside another context",
    (
        set_inst(GpReg.RA, 0x07),
        syscall_inst(GpReg.RA),
        set_inst(GpReg.RB, 0x08),
        halt_inst(GpReg.RB)
    ),
    6,
    blocks = {SYSCALL_BASE: (
        rsr_inst(CsrReg.CAUSE, GpReg.RU, GpReg.RV), jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RETSC)
    )}
)
SYSCALL_ENTRY: int = ENABLED + 2

FAULTING: PinProgram = enabled(
    "faulting", "an instruction which faults, for the interrupt to preempt",
    (set_inst(GpReg.RA, 0x5A), ILLEGAL_WORD, halt_inst(GpReg.RA)),
    4,
    blocks = {HANDLER_BASE: READ_CAUSE_AND_HALT}
)
FAULTING_WORD: int = ENABLED + 1

USER_PROLOGUE: tuple = (
    csr_write_words(CsrReg.MPUCF, USER_PAGE_REGION)
    + csr_write_words(CsrReg.CNTXT, USER_MODE | INTERRUPTS_ENABLED)
)
USER: PinProgram = PinProgram(
    "user", "User Mode, so the entry clears the ring bit and the return restores it",
    words = USER_PROLOGUE + (
        set_inst(GpReg.RA, 0x21),
        alu_inst(Op.ADD, GpReg.RB, GpReg.RA, GpReg.RA),
        syscall_inst(GpReg.RA)
    ),
    steps = len(USER_PROLOGUE) + 4,
    blocks = {SYSCALL_BASE: (halt_inst(GpReg.RA),)},
    enabled_at = len(USER_PROLOGUE)
)

SCRATCHED: PinProgram = enabled(
    "scratched", "non-zero scratch registers and flags for the entry to save",
    (
        set_inst(GpReg.RSCRATCH0, SCRATCH_HIGH),
        set_inst(GpReg.RSCRATCH1, SCRATCH_LOW),
        alu_inst(Op.ADD, GpReg.RA, GpReg.RSCRATCH0, GpReg.RSCRATCH1),
        set_inst(GpReg.RB, 0x01),
        halt_inst(GpReg.RA)
    ),
    5
)

BRANCHES: PinProgram = enabled(
    "branches", "a call and return through RADDR and the scratch pair the handler clobbers",
    (
        set_inst(GpReg.RSCRATCH0, SECOND_BASE >> 8),
        set_inst(GpReg.RSCRATCH1, SECOND_BASE & 0xFF),
        jal_inst(CmpFlag.ALWAYS, GpReg.RSCRATCH0, GpReg.RSCRATCH1),
        halt_inst(GpReg.RA)
    ),
    6,
    blocks = {SECOND_BASE: (
        set_inst(GpReg.RA, 0x77), jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RADDR)
    )}
)

PIN_PROGRAMS: tuple = (STRAIGHT, STACK, SYSCALL, FAULTING, USER, SCRATCHED, BRANCHES)
PIN_CASES: tuple = tuple(
    (program, step) for program in PIN_PROGRAMS for step in range(program.steps)
)

CYCLE_PROFILES: tuple = (ZeroLatency(), FixedLatency(2))

PIN_ANCHOR: int = 2


def program_label(value: object) -> str:
    if (isinstance(value, (PinProgram, MemoryLatency))):
        return value.name
    if (isinstance(value, str)):
        return value
    if (value is None):
        return "fault"
    return f"step{value}"


def landing(states: list, handler: int = INTERRUPT_BASE) -> int:
    for index, state in enumerate(states):
        if (state.pc == handler):
            return index - 1
    return None


def pending_from(states: list) -> int:
    for index, state in enumerate(states):
        if (state.pend_ir):
            return index
    return None


def landed_on(boundary_cycles: tuple, rise: int) -> int:
    seen: int = rise + INT_PIN_LEAD
    for boundary, cycle in enumerate(boundary_cycles):
        if (cycle > seen):
            return boundary
    return None


@mark.parametrize("program", PIN_PROGRAMS + (CALIBRATION, COUNTING), ids = program_label)
def test_a_program_halts_in_the_steps_it_claims(directed: Directed,
                                                program: PinProgram) -> None:
    states: list = directed.oracle(program.image(), program.memmap, steps = program.limit(0),
                                   extns = program.extns)

    assert len(states) - 1 == program.steps, (
        f"the {program.name} program ({program.purpose}) takes {len(states) - 1} steps to halt "
        f"and the campaign interrupts it at each of the {program.steps} it claims; the claim is "
        f"what bounds which oracle steps this campaign fires at"
    )
    assert states[-1].halted
    assert landing(states) is None, "no program of this campaign takes an interrupt on its own"


def calibrate(target: Target, profile: MemoryLatency, pin: tuple) -> RunResult:
    return target.run(CALIBRATION.image(), None, CALIBRATION.limit(), pin, EVERYTHING, profile,
                      reset_extns = DEFAULT_EXTNS)


@mark.parametrize("profile", CYCLE_PROFILES, ids = program_label)
def test_the_first_cycle_of_a_run_cannot_produce_a_pin_edge(target: Target,
                                                            profile: MemoryLatency) -> None:
    swallowed: RunResult = calibrate(target, profile, (IntPulse(None, 0),))
    earliest: RunResult = calibrate(target, profile, (IntPulse(None, INT_PIN_FIRST),))

    assert pending_from(swallowed.states) is None, (
        "the synchroniser initialises to 0b111, so the first cycle of a run supplies both bits "
        "the edge detector reads and a pin asserted during it produces no edge"
    )
    assert pending_from(earliest.states) == 0, (
        "the second cycle is the earliest a pin assertion can be seen from, and it lands on the "
        "boundary the reset sequence produces, which is what pin_for_step(0) is"
    )
    assert pin_for_step(0) == IntPulse(None, INT_PIN_FIRST)


@mark.parametrize("profile", CYCLE_PROFILES, ids = program_label)
def test_the_window_in_which_a_pin_assertion_lands_on_a_boundary(target: Target,
                                                                 profile: MemoryLatency) -> None:
    reference: RunResult = calibrate(target, profile, ())
    cycles: tuple = reference.boundary_cycles

    assert len(cycles) == CALIBRATION.steps, "one boundary per instruction, and no interrupt"
    assert pending_from(reference.states) is None

    anchor: int = cycles[PIN_ANCHOR]
    span: int = cycles[PIN_ANCHOR + 2] - anchor + INT_PIN_LEAD
    landings: dict = {}

    for after in range(span):
        driven: RunResult = calibrate(target, profile, (IntPulse(PIN_ANCHOR, after),))
        landings[after] = pending_from(driven.states)
        assert landings[after] == landed_on(cycles, anchor + after), (
            f"a pin assertion {after} cycles after boundary {PIN_ANCHOR} (cycle {anchor + after}) "
            f"set PendIr in state {landings[after]}, where PendIr is set at the end of cycle "
            f"{anchor + after + INT_PIN_LEAD} and the boundaries of this run are at {cycles}"
        )

    for boundary in (PIN_ANCHOR + 1, PIN_ANCHOR + 2):
        first: int = cycles[boundary - 1] - INT_PIN_LEAD - anchor
        last: int = cycles[boundary] - INT_PIN_LEAD - 1 - anchor
        window: tuple = tuple(
            after for after in range(span) if (landings[after] == boundary)
        )
        assert window == tuple(range(max(first, 0), last + 1)), (
            f"the assertions which land on boundary {boundary} should be exactly the cycles from "
            f"two before boundary {boundary - 1} to three before boundary {boundary}"
        )

    canonical: int = 0
    opens: int = cycles[PIN_ANCHOR] - INT_PIN_LEAD - anchor
    closes: int = cycles[PIN_ANCHOR + 1] - INT_PIN_LEAD - 1 - anchor

    assert pin_for_step(PIN_ANCHOR + 1) == IntPulse(PIN_ANCHOR, canonical)
    assert landings[canonical] == PIN_ANCHOR + 1
    assert opens == -INT_PIN_LEAD, (
        "the window opens two cycles before the boundary it is anchored to, which are cycles the "
        "run has already left, so the canonical assertion cannot sit at its lower edge"
    )
    assert closes > canonical, (
        "and it closes three cycles before the next boundary, which is later than the canonical "
        "assertion because an instruction is never shorter than four cycles"
    )


def test_a_pin_schedule_which_cannot_fire_is_refused(target: Target) -> None:
    unreachable: IntPulse = IntPulse(CALIBRATION.steps + 1)
    with raises(RuntimeError, match = "never raised the pin"):
        calibrate(target, ZeroLatency(), (unreachable,))


def test_an_oracle_step_is_not_a_pin_schedule(target: Target) -> None:
    with raises(TypeError, match = "is not an IntPulse"):
        calibrate(target, ZeroLatency(), (3,))


@mark.parametrize("program, step", PIN_CASES, ids = program_label)
def test_an_interrupt_arrives_at_the_boundary_the_oracle_fires_at(directed: Directed,
                                                                  program: PinProgram,
                                                                  step: int) -> None:
    states: list = directed.run(program.image(), program.memmap, steps = program.limit(),
                                extns = program.extns, interrupts = (step,))
    taken: int = program.lands(step)

    assert landing(states) == taken, (
        f"the oracle fired at step {step}, which interrupts enabled from state {taken} take on "
        f"boundary {taken}, and the design took the interrupt at boundary {landing(states)}"
    )
    assert handler_entries(states, INTERRUPT_BASE) == 1, "one pin edge is one interrupt"
    assert states[taken + 1].csrs["retir"] == states[taken].pc, \
        "RETIR names the instruction the interrupt preempted"
    assert states[-1].halted, (
        f"the {program.name} program did not reach a halt in {program.limit()} steps with the "
        f"interrupt at step {step}"
    )


@mark.exhaustive
@mark.parametrize("profile", CYCLE_PROFILES, ids = program_label)
@mark.parametrize("program", PIN_PROGRAMS, ids = program_label)
def test_every_pin_assertion_in_a_window_lands_on_its_boundary(target: Target, spec: SpecDriver,
                                                               program: PinProgram,
                                                               profile: MemoryLatency) -> None:
    directed: Directed = Directed(target, spec, profile)
    image: bytes = program.image()
    cycles: tuple = directed.journal(image, program.memmap, steps = program.limit(0),
                                     extns = program.extns).boundary_cycles

    for step in range(1, program.steps):
        anchor: int = cycles[step - 1]
        offsets: range = range(0, cycles[step] - INT_PIN_LEAD - anchor)
        assert offsets, f"step {step} has no assertion which lands on it, so it tested nothing"

        for after in offsets:
            states: list = directed.run(image, program.memmap, steps = program.limit(),
                                        extns = program.extns, interrupts = (step,),
                                        pin = (IntPulse(step - 1, after),))
            assert landing(states) == program.lands(step), (
                f"an assertion {after} cycles after boundary {step - 1} was taken on boundary "
                f"{landing(states)} rather than {program.lands(step)}"
            )


def test_a_pin_held_for_the_rest_of_the_run_takes_one_interrupt(directed: Directed) -> None:
    program: PinProgram = COUNTING
    step: int = ENABLED + PIN_ANCHOR + 1
    held: tuple = (IntPulse(step - 1, 0, HELD_CYCLES),)

    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,),
                                pin = held)
    result: RunResult = directed.journal(program.image(), steps = program.limit(), pin = held)
    rise, fall = result.pin.windows[0]

    assert landing(states) == step
    assert handler_entries(states, INTERRUPT_BASE) == 1, (
        "an interrupt is taken on the edge of the pin and not on its level, so holding it active "
        "over several instructions must take exactly one"
    )
    assert fall > result.cycles, "the pin was still active when the run ended"
    assert sum(1 for cycle in result.boundary_cycles if (rise <= cycle)) > 1, \
        "and it was held across more than one instruction boundary"


def test_two_pin_edges_in_one_run_take_two_interrupts(directed: Directed) -> None:
    program: PinProgram = COUNTING
    first: int = ENABLED + PIN_ANCHOR
    second: int = first + len(program.handler) + 2

    states: list = directed.run(program.image(), steps = program.limit(taken = 2),
                                interrupts = (first, second))

    assert handler_entries(states, INTERRUPT_BASE) == 2
    assert states[first + 1].pc == INTERRUPT_BASE
    assert states[second + 1].pc == INTERRUPT_BASE
    assert states[-1].halted


def returned_from(states: list, taken: int, handler: tuple) -> int:
    return taken + 1 + len(handler)


def test_cx_10_a_pin_edge_during_an_interrupt_entry_sets_pend_ir_again(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    step: int = ENABLED + 3
    states: list = directed.run(program.image(), steps = program.limit(taken = 2),
                                interrupts = (step, step + 1))
    returned: int = returned_from(states, step, program.handler)

    assert handler_entries(states, INTERRUPT_BASE) == 2, (
        "the second edge arrives during the entry of the first interrupt, after the entry has "
        "consumed the first edge, so it sets CNTXT.PendIr again"
    )
    assert states[step + 1].pend_ir, \
        "it stays pending through the handler, where the interrupt context masks it"
    assert landing(states[returned:]) == 0, \
        "and is taken on the boundary right after the return, with no instruction between"
    assert states[returned + 1].csrs["retir"] == addr_of(step), \
        "RETIR names the instruction the first interrupt preempted, which has still not run"
    assert states[-1].halted


@mark.parametrize("profile", CYCLE_PROFILES, ids = program_label)
def test_cx_10_an_edge_on_the_cycle_the_interrupt_is_taken_sets_pend_ir_again(
        target: Target, spec: SpecDriver, profile: MemoryLatency) -> None:
    directed: Directed = Directed(target, spec, profile)
    program: PinProgram = COUNTING
    image: bytes = program.image()
    step: int = ENABLED + PIN_ANCHOR
    first: IntPulse = pin_for_step(step)

    taken: tuple = directed.journal(image, steps = program.limit(),
                                    pin = (first,)).boundary_cycles
    colliding: IntPulse = IntPulse(step - 1, taken[step] - INT_PIN_LEAD - taken[step - 1])
    pin: tuple = (first, colliding)

    result: RunResult = directed.journal(image, steps = program.limit(taken = 2), pin = pin)
    assert result.pin.windows[1][0] + INT_PIN_LEAD == result.boundary_cycles[step], \
        "the second edge is detected on the cycle the first interrupt is taken and PendIr cleared"

    states: list = directed.run(image, steps = program.limit(taken = 2),
                                interrupts = (step, step + 1), pin = pin)

    assert landing(states) == step
    assert states[step + 1].pend_ir, (
        "an edge on the cycle PendIr is cleared sets it again, rather than being absorbed into "
        "the interrupt being taken"
    )
    assert handler_entries(states, INTERRUPT_BASE) == 2
    assert states[-1].halted


WAITING_PROFILES: tuple = (FixedLatency(2), FixedLatency(4))


@mark.parametrize("profile", WAITING_PROFILES, ids = program_label)
def test_an_interrupt_pending_during_a_fetch_is_taken_when_the_fetch_completes(
        target: Target, spec: SpecDriver, profile: MemoryLatency) -> None:
    directed: Directed = Directed(target, spec, profile)
    program: PinProgram = COUNTING
    image: bytes = program.image()
    step: int = ENABLED + PIN_ANCHOR + 1

    cycles: tuple = directed.journal(image, steps = program.limit(0)).boundary_cycles
    late: IntPulse = IntPulse(step - 1, cycles[step] - INT_PIN_LEAD - 2 - cycles[step - 1])
    result: RunResult = directed.journal(image, steps = program.limit(), pin = (late,))
    pending: int = result.pin.windows[0][0] + INT_PIN_LEAD + 1
    reads: list = [access.addr for access in result.bfm.accesses]
    vector: int = reads.index(INTERRUPT_VECTOR)

    assert pending < result.boundary_cycles[step], "PendIr is set before the fetch completes"
    assert reads[vector - 1] == addr_of(step), (
        "the fetch of the preempted instruction had started before PendIr was set, and it "
        "completed before the interrupt was taken, so this is the second take point"
    )

    states: list = directed.run(image, steps = program.limit(), interrupts = (step,),
                                pin = (late,))

    assert landing(states) == step, (
        "an interrupt which becomes pending while a fetch is in flight is taken when the fetch "
        "completes, so PendIr must not be cleared while the fetch is still waiting"
    )
    assert states[step + 1].csrs["retir"] == addr_of(step)
    assert handler_entries(states, INTERRUPT_BASE) == 1
    assert states[-1].halted


def test_cx_26_an_interrupt_is_taken_inside_a_system_call_context(
        directed: Directed) -> None:
    program: PinProgram = SYSCALL
    step: int = SYSCALL_ENTRY
    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,))
    entry: MisaState = states[step + 1]

    assert entry.pc == INTERRUPT_BASE, (
        "the edge arrives during the system call's vector read, and a system call context does "
        "not mask interrupts, so the interrupt is taken at the boundary the handler starts on"
    )
    assert entry.in_sc and entry.in_ir, "the two contexts nest"
    assert entry.csrs["retir"] == SYSCALL_BASE, \
        "RETIR names the first instruction of the system call handler"

    returned: MisaState = states[returned_from(states, step, program.handler)]
    assert returned.in_sc and not returned.in_ir, \
        "leaving the interrupt context leaves the system call context it nested inside"
    assert states[-1].halted


def test_an_interrupt_taken_in_user_mode_returns_to_user_mode(directed: Directed) -> None:
    program: PinProgram = USER
    step: int = len(USER_PROLOGUE) + 1

    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,))
    preempted: MisaState = states[step]
    entry: MisaState = states[step + 1]
    returned: MisaState = states[returned_from(states, step, program.handler)]

    assert preempted.ring == 1, "the program is in User Mode by this step"
    assert entry.ring == 0, "the handler is entered in Machine Mode, like every other handler"
    assert entry.ring_ir == 1, "with the ring bit saved in CNTXT.RingIr"
    assert entry.ring_sc == 0, "and not in CNTXT.RingSc"
    assert returned.ring == 1, "the return restores it"
    assert returned.pc == preempted.pc, "and goes back to the instruction it preempted"
    assert states[-1].halted


def test_a_pin_edge_during_a_return_from_an_interrupt_is_taken_right_after_it(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    step: int = ENABLED + 2
    returning: int = step + len(program.handler)
    chained: int = returning + 1

    states: list = directed.run(program.image(), steps = program.limit(taken = 2),
                                interrupts = (step, chained),
                                pin = (pin_for_step(step), IntPulse(returning, 0)))

    assert states[returning].pc == INTERRUPT_BASE + 2 * (len(program.handler) - 1), \
        "the boundary the second assertion is anchored to is the return instruction"
    assert handler_entries(states, INTERRUPT_BASE) == 2, (
        "an edge during the return lands while the interrupt context still masks it, and is "
        "taken as soon as the return unmasks"
    )
    assert states[chained + 1].pc == INTERRUPT_BASE
    assert states[chained + 1].csrs["retir"] == addr_of(step)
    assert states[-1].halted


def test_an_injected_pending_interrupt_is_taken_at_the_first_boundary(directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    image: bytes = program.image()
    state: MisaState = directed.seed(image, cntxt = CntxtField.PEND_IR | CntxtField.EN_IR)

    states: list = directed.resume(state, image, steps = program.limit())

    assert states[0].pend_ir, "the injected state is the one which carries it"
    assert landing(states) == 0
    assert states[1].csrs["retir"] == PROGRAM_BASE
    assert not states[1].pend_ir, "taking the interrupt consumes it"
    assert states[-1].halted


TOP_WORD: int = 0xFFFF


def test_cx_22_an_interrupt_preempts_the_fetch_a_program_counter_overflow_faults(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    image: bytes = program.image()
    overflowing: MisaState = directed.seed(image, pc = TOP_WORD, cntxt = CntxtField.EN_IR)

    faulted: list = directed.resume(overflowing, image, steps = program.limit())
    expect_fault(faulted, FaultKind.PC_OVERFLOW, at = TOP_WORD)
    assert landing(faulted) is None, "with no interrupt pending the fetch is what faults"

    pending: MisaState = replace(
        overflowing, csrs = {**overflowing.csrs, "cntxt": CntxtField.EN_IR | CntxtField.PEND_IR}
    )
    states: list = directed.resume(pending, image, steps = program.limit())
    entry: MisaState = states[1]

    assert landing(states) == 0, "the interrupt is taken instead of the faulting fetch"
    assert entry.csrs["retir"] == TOP_WORD
    assert entry.masked_csr("cause") == 0x0000, "no fault was raised"
    expect_fault(states, FaultKind.PC_OVERFLOW, at = TOP_WORD)
    assert handler_index(states, INTERRUPT_BASE) < handler_index(states, HANDLER_BASE), \
        "the return goes back to 0xffff, and that is where the fault is raised"


@mark.parametrize("step", (ENABLED + 1, ENABLED + 4), ids = program_label)
def test_int_01_retir_names_the_preempted_instruction(directed: Directed, step: int) -> None:
    program: PinProgram = STRAIGHT
    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,))
    entry: MisaState = states[step + 1]

    assert entry.csrs["retir"] == addr_of(step), (
        f"RETIR is {entry.csrs['retir']:#06x} where the interrupt preempted the instruction at "
        f"{addr_of(step):#06x}"
    )
    assert entry.csrs["retir"] != addr_of(step - 1), \
        "and not the instruction which completed before it"


def test_int_07_a_pin_edge_inside_an_interrupt_context_is_taken_after_the_return(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    step: int = ENABLED + 2
    inside: int = step + 1
    returned: int = returned_from([], step, program.handler)

    states: list = directed.run(program.image(), steps = program.limit(taken = 2),
                                interrupts = (step, inside + 1),
                                pin = (pin_for_step(step), IntPulse(inside, 0)))

    assert states[inside].pc == INTERRUPT_BASE, "the second assertion is made inside the handler"
    assert states[inside + 1].pend_ir and states[inside + 1].in_ir, \
        "the edge latches while the interrupt context masks it"
    assert handler_entries(states, INTERRUPT_BASE) == 2, (
        "an edge raised while the processor is in an interrupt context is deferred rather than "
        "discarded, so a second interrupt is taken after the return"
    )
    assert landing(states[returned:]) == 0, "and it is taken right after the return"
    assert states[-1].halted


@mark.parametrize("cycles", (1, HELD_CYCLES), ids = ("pulse", "held"))
def test_int_08_a_pin_edge_with_the_extension_disabled_is_discarded(directed: Directed,
                                                                    cycles: int) -> None:
    program: PinProgram = replace(STRAIGHT, extns = NO_INTERRUPT)
    step: int = ENABLED + 3

    states: list = directed.run(program.image(), steps = program.limit(0),
                                extns = program.extns, interrupts = (step,),
                                pin = (replace(pin_for_step(step), cycles = cycles),))

    assert not any(state.pend_ir for state in states), \
        "with the Interrupt Extension disabled the pin edge is not even latched"
    assert handler_entries(states, INTERRUPT_BASE) == 0
    assert len(states) - 1 == program.steps, "the program ran to its end untouched"
    assert states[-1].halted


ENABLE_EXTENSION_WORDS: tuple = csr_write_words(CsrReg.EXTNS, Extn.DYNAMICHW | Extn.INTERRUPT)


@mark.parametrize("cycles", (1, HELD_CYCLES), ids = ("pulse", "held"))
def test_int_08_an_edge_lost_while_disabled_is_not_revived_by_enabling_the_extension(
        directed: Directed, cycles: int) -> None:
    program: PinProgram = PinProgram(
        "enabling", "a program which turns interrupts on after the pin has fired",
        words = (set_inst(GpReg.RA, 0x01),) + ENABLE_EXTENSION_WORDS + ENABLE_INTERRUPTS + (
            set_inst(GpReg.RB, 0x02), set_inst(GpReg.RC, 0x03), halt_inst(GpReg.RA)
        ),
        steps = 10,
        extns = Extn.DYNAMICHW
    )

    states: list = directed.run(program.image(), steps = program.limit(0), extns = program.extns,
                                interrupts = (0,),
                                pin = (replace(pin_for_step(0), cycles = cycles),))

    assert states[4].masked_csr("extns") == (Extn.DYNAMICHW | Extn.INTERRUPT), \
        "the program does enable the extension, four instructions in"
    assert states[7].en_ir, "and then interrupts, three instructions later"
    assert not any(state.pend_ir for state in states), (
        "the edge was lost while the extension was disabled and enabling it does not bring the "
        "interrupt back; no interrupt is taken until the pin is next asserted"
    )
    assert handler_entries(states, INTERRUPT_BASE) == 0
    assert states[-1].halted


LATE_AFTER_HALT: tuple = (24, 40)


@mark.parametrize("after", LATE_AFTER_HALT, ids = lambda after: f"after{after}")
def test_int_09_a_pin_edge_after_a_halt_does_nothing(directed: Directed, after: int) -> None:
    program: PinProgram = STRAIGHT
    image: bytes = program.image()
    halting: int = program.steps - 1

    result: RunResult = directed.journal(image, steps = program.limit(0),
                                         pin = (IntPulse(halting, after),), linger = HALT_LINGER)
    expected: MisaState = directed.oracle(image, steps = program.limit(0))[-1]

    assert result.states[-1].halted
    assert not result.states[-1].pend_ir, "a halted processor does not latch a pin edge"
    assert landing(result.states) is None
    assert INTERRUPT_VECTOR not in result.bfm.addresses_touched(), \
        "a halted processor does not read the interrupt vector"
    assert not expected.diff(result.states[-1]), \
        "and the state it halted in is the one it would have halted in with the pin idle"


def test_an_edge_during_the_halting_instruction_latches_in_the_design_only(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    image: bytes = program.image()
    halting: int = program.steps - 1

    result: RunResult = directed.journal(image, steps = program.limit(0),
                                         pin = (IntPulse(halting, 0),), linger = HALT_LINGER)
    expected: MisaState = directed.oracle(image, steps = program.limit(0))[-1]
    final: MisaState = result.states[-1]

    assert final.halted and final.pend_ir
    assert landing(result.states) is None
    assert INTERRUPT_VECTOR not in result.bfm.addresses_touched()
    assert expected.diff(replace(final, csrs = {**final.csrs, "cntxt": expected.csrs["cntxt"]})) \
        == [], "PendIr is the only difference from the state the oracle halts in"


def test_int_10_an_instruction_which_would_fault_is_preempted_and_faults_after_the_return(
        directed: Directed) -> None:
    program: PinProgram = FAULTING
    step: int = FAULTING_WORD

    states: list = directed.run(program.image(), program.memmap, steps = program.limit(),
                                interrupts = (step,))
    entry: MisaState = states[step + 1]

    assert entry.pc == INTERRUPT_BASE
    assert entry.csrs["retir"] == addr_of(step), "RETIR names the instruction which would fault"
    assert entry.masked_csr("cause") == 0x0000 and entry.csrs["fault"] == 0x0000, \
        "the instruction is not executed, so it has not raised its fault yet"

    expect_fault(states, FaultKind.ILLEGAL, at = addr_of(step))
    assert handler_index(states, INTERRUPT_BASE) < handler_index(states, HANDLER_BASE), \
        "the fault is raised after the return from the interrupt, not before it"
    assert states[-1].halted


def test_int_11_an_interrupt_does_not_change_the_cause_register(directed: Directed) -> None:
    program: PinProgram = enabled(
        "marked", "a program which leaves a recognisable CAUSE for the interrupt to not disturb",
        csr_write_words(CsrReg.CAUSE, CAUSE_MARK) + (
            set_inst(GpReg.RA, 0x01), set_inst(GpReg.RB, 0x02), halt_inst(GpReg.RA)
        ),
        6
    )
    step: int = ENABLED + 4

    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,))
    entry: MisaState = states[step + 1]
    returned: MisaState = states[returned_from(states, step, program.handler)]

    assert states[step].masked_csr("cause") == CAUSE_MARK, "the program wrote it"
    assert entry.masked_csr("cause") == CAUSE_MARK, (
        "taking an interrupt does not touch CAUSE the way a system call or a fault does, so the "
        "handler can read what the interrupted code left there"
    )
    assert entry.csrs["fault"] == 0x0000, "and it is not a fault, so FAULT is not written either"
    assert returned.masked_csr("cause") == CAUSE_MARK, "nor does the return disturb it"
    assert states[-1].halted


VECTOR_READS: tuple = (
    (None, "w", FaultKind.UNMAPPED_ADDRESS, "unmapped-low"),
    ("w", None, FaultKind.INVALID_ACCESS, "unreadable-low"),
    ("rw", None, FaultKind.UNMAPPED_ADDRESS, "unmapped-high")
)


@mark.parametrize("low, high, kind, name", VECTOR_READS, ids = program_label)
def test_vec_05_an_unreadable_interrupt_vector_discards_the_entry(directed: Directed, low: str,
                                                                  high: str, kind: int,
                                                                  name: str) -> None:
    program: PinProgram = SCRATCHED
    memmap: MemMap = memmap_with((
        (INTERRUPT_VECTOR, INTERRUPT_VECTOR, low),
        (INTERRUPT_VECTOR + 1, INTERRUPT_VECTOR + 1, high)
    ))
    step: int = ENABLED + 3

    states: list = directed.run(program.image(), memmap, steps = program.limit(),
                                interrupts = (step,))
    preempted: MisaState = states[step]
    entry: MisaState = expect_fault(states, kind, AccessKind.READ, at = INTERRUPT_VECTOR)

    assert preempted.csrs["rscir"] == 0x0000, "nothing has been saved before the interrupt"
    assert preempted.pend_ir, "the interrupt is pending at the boundary it is taken on"
    assert (preempted.gp_regs[GpReg.RSCRATCH0] == SCRATCH_HIGH) \
        and (preempted.gp_regs[GpReg.RSCRATCH1] == SCRATCH_LOW) \
        and (preempted.masked_csr("flags") == SCRATCH_FLAGS), \
        "and the program has put something in the registers the entry would have saved"

    assert handler_entries(states, INTERRUPT_BASE) == 0, "the interrupt is discarded"
    assert not entry.pend_ir, (
        "discarding it clears CNTXT.PendIr, so the fault handler is not preempted by the same "
        "interrupt over and over"
    )
    assert entry.csrs["retir"] == 0x0000, \
        "the entry is discarded along with the rest of the event that raised the fault"
    assert not entry.in_ir, "the discarded entry must not leave an interrupt context"
    assert (entry.csrs["rscir"] == 0x0000) and (entry.flags_ir == 0x0), \
        "and the saved RSCRATCH and FLAGS are never written"
    assert (entry.gp_regs[GpReg.RSCRATCH0] == SCRATCH_HIGH) \
        and (entry.gp_regs[GpReg.RSCRATCH1] == SCRATCH_LOW), \
        "nor are the live registers disturbed"
    assert entry.csrs["fault"] == INTERRUPT_VECTOR, \
        "the lower address of the vector is the one reported, whichever byte failed"


def test_rst_04_pin_activity_before_reset_is_discarded(directed: Directed) -> None:
    program: PinProgram = CALIBRATION

    states: list = directed.run(program.image(), steps = program.limit(0),
                                pin = (IntPulse(None, 0, HELD_CYCLES),))

    assert pending_from(states) is None, (
        "a pin which is already active when the processor leaves reset produces no edge, because "
        "the synchroniser initialises to the active level; any activity before reset is discarded"
    )
    assert len(states) - 1 == program.steps, "the program ran to its end untouched"
    assert states[-1].halted


def test_rst_04_an_interrupt_is_pending_once_the_pin_is_next_asserted(directed: Directed) -> None:
    program: PinProgram = CALIBRATION
    step: int = PIN_ANCHOR + 1
    released: tuple = (IntPulse(None, 0, RESET_HOLD), pin_for_step(step))

    states: list = directed.run(program.image(), steps = program.limit(0), interrupts = (step,),
                                pin = released)
    result: RunResult = directed.journal(program.image(), steps = program.limit(0),
                                         pin = released)
    held, asserted = result.pin.windows

    assert held[1] < asserted[0], (
        "the pin falls after reset and is asserted again later, which is the edge the manual "
        "requires to be latched"
    )
    assert pending_from(states) == step
    assert states[-1].halted


def test_cx_02_an_edge_before_interrupts_are_enabled_is_taken_right_after_the_write(
        directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (0,))

    assert all(state.pend_ir and not state.en_ir for state in states[:ENABLED]), \
        "the edge after reset latches while interrupts are still disabled"
    assert landing(states) == ENABLED, \
        "and the interrupt is taken on the boundary right after the write which enables them"
    assert states[ENABLED + 1].csrs["retir"] == addr_of(ENABLED)
    assert handler_entries(states, INTERRUPT_BASE) == 1
    assert states[-1].halted


PENDING: int = CntxtField.EN_IR | CntxtField.PEND_IR

RETI_WORD: int = jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RETIR)
RETS_WORD: int = jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.RETSC)

TAIL: tuple = (set_inst(GpReg.RA, 0x01), set_inst(GpReg.RB, 0x02), halt_inst(GpReg.RA))

SAVED_FLAGS: int = flags_word(z = 0, c = 1, n = 1, v = 0)
WRITTEN_FLAGS: int = flags_word(z = 1, c = 0, n = 0, v = 1)


def flags_ir(flags: int) -> int:
    return flags << 8


def injected(directed: Directed, words: tuple, blocks: dict = None, memmap: MemMap = EVERYTHING,
             steps: int = None, interrupts: tuple = (), **seeded: object) -> list:
    image: bytes = directed_image(words, blocks = blocks)
    seeded.setdefault("cntxt", PENDING)
    state: MisaState = directed.seed(image, memmap, **seeded)
    return directed.resume(state, image, memmap, steps = steps, interrupts = interrupts)


def scratch_pair(state: MisaState) -> int:
    return (state.gp_regs[GpReg.RSCRATCH0] << 8) | state.gp_regs[GpReg.RSCRATCH1]


MASKINGS: tuple = (
    ("en-ir-clear", 0x0000, DEFAULT_EXTNS, True),
    ("in-ir-set", CntxtField.EN_IR | CntxtField.IN_IR, DEFAULT_EXTNS, True),
    ("extension-disabled", CntxtField.EN_IR, NO_INTERRUPT, False)
)


@mark.parametrize("name, cntxt, extns, latched", MASKINGS, ids = program_label)
def test_cx_06_a_masked_edge_latches_and_a_disabled_one_is_discarded(directed: Directed,
                                                                      name: str, cntxt: int,
                                                                      extns: int,
                                                                      latched: bool) -> None:
    program: PinProgram = CALIBRATION
    image: bytes = program.image()
    step: int = PIN_ANCHOR + 1
    state: MisaState = directed.seed(image, extns = extns, cntxt = cntxt)

    states: list = directed.resume(state, image, steps = program.limit(0), interrupts = (step,))

    assert landing(states) is None, "no masked interrupt is taken"
    if (latched):
        assert pending_from(states) == step, "a masked edge sets CNTXT.PendIr where it lands"
        assert all(state.pend_ir for state in states[step:]), "and it stays set"
    else:
        assert pending_from(states) is None, \
            "an edge while the Interrupt Extension is disabled is discarded, not latched"
    assert len(states) - 1 == program.steps and states[-1].halted


UNMASKINGS: tuple = (
    ("en-ir-set", CntxtField.PEND_IR, DEFAULT_EXTNS,
     csr_write_words(CsrReg.CNTXT, CntxtField.EN_IR)),
    ("in-ir-cleared", PENDING | CntxtField.IN_IR, DEFAULT_EXTNS,
     csr_write_words(CsrReg.CNTXT, CntxtField.EN_IR)),
    ("reti", PENDING | CntxtField.IN_IR, DEFAULT_EXTNS, (RETI_WORD,)),
    ("extension-enabled", PENDING, NO_INTERRUPT, csr_write_words(CsrReg.EXTNS, DEFAULT_EXTNS))
)


@mark.parametrize("name, cntxt, extns, unmasking", UNMASKINGS, ids = program_label)
def test_cx_07_an_unmasking_instruction_lets_the_next_boundary_take_the_interrupt(
        directed: Directed, name: str, cntxt: int, extns: int, unmasking: tuple) -> None:
    resumed: int = addr_of(len(unmasking))
    states: list = injected(directed, unmasking + TAIL, cntxt = cntxt, extns = extns,
                            csrs = {"retir": resumed})

    assert all(state.pend_ir for state in states[:len(unmasking) + 1]), \
        "the interrupt is pending, and masked, until the unmasking instruction completes"
    assert landing(states) == len(unmasking), \
        "it is taken on the boundary right after that instruction, with no shadow cycle"
    assert states[len(unmasking) + 1].csrs["retir"] == resumed


@mark.parametrize("step, taken", ((2, True), (3, False)), ids = ("before", "after"))
def test_cx_08_a_write_which_clears_en_ir_blocks_the_very_next_boundary(directed: Directed,
                                                                        step: int,
                                                                        taken: bool) -> None:
    words: tuple = csr_write_words(CsrReg.CNTXT, 0x0000) + TAIL
    writing: int = len(words) - len(TAIL) - 1

    states: list = injected(directed, words, cntxt = CntxtField.EN_IR, interrupts = (step,))

    if (taken):
        assert landing(states) == writing, (
            "an edge which lands at the boundary of the WSR is taken there, preempting it, "
            "because the write has not happened yet"
        )
        return
    assert landing(states) is None, (
        "an edge which lands during the WSR finds EnIr already clear at the next boundary, so "
        "there is no grace period in which it is still taken"
    )
    assert states[step].pend_ir and not states[step].en_ir
    assert states[-1].halted and states[-1].pend_ir


def test_cx_09_a_tail_chained_entry_saves_what_the_return_restored(directed: Directed) -> None:
    program: PinProgram = STRAIGHT
    step: int = ENABLED + 3
    inside: int = step + 1
    returned: int = returned_from([], step, program.handler)

    states: list = directed.run(program.image(), steps = program.limit(taken = 2),
                                interrupts = (step, inside + 1),
                                pin = (pin_for_step(step), IntPulse(inside, 0)))
    first: MisaState = states[step + 1]
    back: MisaState = states[returned]
    chained: MisaState = states[returned + 1]

    assert first.flags_ir != 0x0, "the first interrupt preempted live flags"
    assert landing(states[returned:]) == 0, "the second interrupt is taken right after RETI"
    assert chained.csrs["retir"] == back.pc == addr_of(step), \
        "RETIR is the target of the RETI, which is the instruction still not run"
    assert chained.csrs["rscir"] == scratch_pair(back) == first.csrs["rscir"], \
        "RSCIR is saved again from the scratch pair the RETI restored"
    assert chained.flags_ir == back.masked_csr("flags") == first.flags_ir, \
        "and CNTXT.FlagsIr from the FLAGS it restored"
    assert states[-1].halted


def test_cx_11_an_unreadable_interrupt_vector_does_not_livelock(directed: Directed) -> None:
    memmap: MemMap = memmap_with(((INTERRUPT_VECTOR, INTERRUPT_VECTOR + 1, None),))
    fault_handler: tuple = (set_inst(GpReg.RC, 0x01), set_inst(GpReg.RD, 0x02), halt_inst())

    states: list = injected(directed, TAIL, blocks = {HANDLER_BASE: fault_handler},
                            memmap = memmap)
    entry: MisaState = expect_fault(states, FaultKind.UNMAPPED_ADDRESS, AccessKind.READ,
                                    at = INTERRUPT_VECTOR)

    assert not entry.pend_ir, "the failed entry clears CNTXT.PendIr"
    assert entry.en_ir and not entry.in_ir, \
        "and commits nothing else, so the fault handler runs unmasked"
    assert handler_entries(states, HANDLER_BASE) == 1, \
        "the fault handler is not preempted by the same interrupt, which would fault again"
    assert states[-1].halted and states[-1].pc == addr_of(len(fault_handler) - 1, HANDLER_BASE)


@mark.parametrize("after", LATE_AFTER_HALT, ids = lambda after: f"after{after}")
def test_cx_12_a_halted_processor_does_not_latch_a_pin_edge(directed: Directed,
                                                            after: int) -> None:
    program: PinProgram = CALIBRATION
    result: RunResult = directed.journal(program.image(), steps = program.limit(0),
                                         pin = (IntPulse(program.steps - 1, after),),
                                         linger = HALT_LINGER)

    assert result.states[-1].halted
    assert pending_from(result.states) is None, (
        "with interrupts disabled CNTXT.PendIr is the only witness of an edge, and an edge "
        "after the halt leaves it clear"
    )


RSCIR_WRITTEN: int = 0xBEEF


def test_cx_13_a_return_restores_the_scratch_pair_from_rscir_high_byte_first(
        directed: Directed) -> None:
    handler: tuple = csr_write_words(CsrReg.RSCIR, RSCIR_WRITTEN) + (RETI_WORD,)
    states: list = injected(directed, TAIL, blocks = {INTERRUPT_BASE: handler},
                            regs = {GpReg.RSCRATCH0: SCRATCH_HIGH, GpReg.RSCRATCH1: SCRATCH_LOW})
    entry: MisaState = states[1]
    returned: MisaState = states[1 + len(handler)]

    assert entry.csrs["rscir"] == (SCRATCH_HIGH << 8) | SCRATCH_LOW, \
        "the entry saves RSCRATCH0 in the high byte of RSCIR and RSCRATCH1 in the low byte"
    assert returned.pc == PROGRAM_BASE
    assert returned.gp_regs[GpReg.RSCRATCH0] == RSCIR_WRITTEN >> 8
    assert returned.gp_regs[GpReg.RSCRATCH1] == RSCIR_WRITTEN & 0xFF, \
        "and RETI restores them from what the handler wrote, in the same order"


def test_cx_14_a_return_restores_flags_from_flags_ir_as_the_handler_left_it(
        directed: Directed) -> None:
    rewritten: int = CntxtField.EN_IR | CntxtField.IN_IR | flags_ir(WRITTEN_FLAGS)
    handler: tuple = csr_write_words(CsrReg.CNTXT, rewritten) + (RETI_WORD,)
    states: list = injected(directed, TAIL, blocks = {INTERRUPT_BASE: handler},
                            csrs = {"flags": SAVED_FLAGS})
    entry: MisaState = states[1]
    returned: MisaState = states[1 + len(handler)]

    assert entry.flags_ir == SAVED_FLAGS, "the entry saves FLAGS in CNTXT.FlagsIr"
    assert returned.pc == PROGRAM_BASE
    assert returned.masked_csr("flags") == WRITTEN_FLAGS, \
        "and RETI restores FLAGS from what the handler wrote there"


NO_PRIVILEGE: int = DEFAULT_EXTNS & ~Extn.PRIVILEGE
ENABLE_PRIVILEGE: tuple = csr_write_words(CsrReg.EXTNS, DEFAULT_EXTNS)
DISABLE_PRIVILEGE: tuple = csr_write_words(CsrReg.EXTNS, NO_PRIVILEGE)


def test_cx_16_enabling_privilege_inside_a_handler_restores_a_stale_ring_ir(
        directed: Directed) -> None:
    handler: tuple = ENABLE_PRIVILEGE + (RETI_WORD,)
    states: list = injected(directed, TAIL, blocks = {INTERRUPT_BASE: handler},
                            extns = NO_PRIVILEGE, cntxt = PENDING | CntxtField.RING_IR)
    entry: MisaState = states[1]
    returned: MisaState = states[1 + len(handler)]

    assert entry.ring_ir == 1, \
        "the entry does not save the ring bit while the extension is disabled, so RingIr is stale"
    assert returned.ring == 1, "and RETI, with the extension enabled again, restores it anyway"
    expect_fault(states, FaultKind.PRIV_ACCESS, AccessKind.EXECUTE, at = PROGRAM_BASE)


def test_cx_31_disabling_privilege_inside_a_handler_skips_the_ring_restore(
        directed: Directed) -> None:
    handler: tuple = DISABLE_PRIVILEGE + (RETI_WORD,)
    states: list = injected(directed, TAIL, blocks = {INTERRUPT_BASE: handler},
                            cntxt = PENDING | CntxtField.RING)
    entry: MisaState = states[1]
    returned: MisaState = states[1 + len(handler)]

    assert entry.ring_ir == 1 and entry.ring == 0, "the entry saved User Mode and left it"
    assert returned.pc == PROGRAM_BASE
    assert returned.ring == 0 and returned.ring_ir == 1, \
        "RETI with the extension disabled does not restore the ring bit from CNTXT.RingIr"
    assert states[-1].halted


THREAD_RSCIR: int = 0xB0B1


def test_cx_20_a_handler_can_switch_to_another_thread(directed: Directed) -> None:
    switched: int = CntxtField.EN_IR | CntxtField.IN_IR | flags_ir(WRITTEN_FLAGS)
    handler: tuple = (
        csr_write_words(CsrReg.RETIR, SECOND_BASE)
        + csr_write_words(CsrReg.RSCIR, THREAD_RSCIR)
        + csr_write_words(CsrReg.CNTXT, switched)
        + (RETI_WORD,)
    )
    other: tuple = (set_inst(GpReg.RB, 0xB1), halt_inst(GpReg.RB))
    states: list = injected(directed, TAIL,
                            blocks = {INTERRUPT_BASE: handler, SECOND_BASE: other})
    resumed: MisaState = states[1 + len(handler)]

    assert resumed.pc == SECOND_BASE, "RETI resumes the thread the handler named"
    assert scratch_pair(resumed) == THREAD_RSCIR
    assert resumed.masked_csr("flags") == WRITTEN_FLAGS, \
        "with that thread's scratch pair and flags"
    assert not resumed.in_ir and resumed.en_ir
    assert states[-1].halted and states[-1].gp_regs[GpReg.RB] == 0xB1


NESTED_MARK: int = 0x99
NESTING_HANDLER: tuple = (
    alu_inst(Op.OR, GpReg.RW, GpReg.RW, GpReg.RW),
    jmp_inst(CmpFlag.NOT_EQUAL, GpReg.RX, GpReg.RY),       # RW is set once the handler is nested
    rsr_inst(CsrReg.CNTXT, GpReg.RC, GpReg.RD),
    rsr_inst(CsrReg.RETIR, GpReg.RE, GpReg.RF),
    rsr_inst(CsrReg.RSCIR, GpReg.RU, GpReg.RV),
    set_inst(GpReg.RW, 0x01)
) + csr_write_words(CsrReg.CNTXT, CntxtField.EN_IR) + (
    set_inst(GpReg.RT, 0x11),
    wsr_inst(CsrReg.CNTXT, GpReg.RC, GpReg.RD),
    wsr_inst(CsrReg.RETIR, GpReg.RE, GpReg.RF),
    wsr_inst(CsrReg.RSCIR, GpReg.RU, GpReg.RV),
    RETI_WORD
)
UNMASKED: int = 1 + NESTING_HANDLER.index(set_inst(GpReg.RT, 0x11))


def test_cx_21_a_handler_can_unmask_itself_and_take_a_nested_interrupt(
        directed: Directed) -> None:
    nested: tuple = (set_inst(GpReg.RZ, NESTED_MARK), RETI_WORD)
    states: list = injected(
        directed, TAIL, blocks = {INTERRUPT_BASE: NESTING_HANDLER, SECOND_BASE: nested},
        interrupts = (UNMASKED,), csrs = {"flags": SAVED_FLAGS},
        regs = {
            GpReg.RX: SECOND_BASE >> 8, GpReg.RY: SECOND_BASE & 0xFF,
            GpReg.RSCRATCH0: SCRATCH_HIGH, GpReg.RSCRATCH1: SCRATCH_LOW
        }
    )
    resumed: int = next(index for index, state in enumerate(states)
                        if (index > 0) and (state.pc == PROGRAM_BASE))
    back: MisaState = states[resumed]

    assert states[UNMASKED + 1].pc == INTERRUPT_BASE, \
        "the nested interrupt is taken as soon as the handler clears CNTXT.InIr"
    assert states[UNMASKED + 1].csrs["retir"] == addr_of(UNMASKED - 1, INTERRUPT_BASE)
    assert handler_entries(states, INTERRUPT_BASE) == 2
    assert back.gp_regs[GpReg.RZ] == NESTED_MARK, "the nested handler ran"
    assert scratch_pair(back) == (SCRATCH_HIGH << 8) | SCRATCH_LOW
    assert back.masked_csr("flags") == SAVED_FLAGS, \
        "and the outer return, from the CNTXT, RETIR and RSCIR it restored, resumes the thread"
    assert not back.in_ir and back.en_ir
    assert states[-1].halted


def test_cx_22_a_sequential_overflow_is_raised_before_the_interrupt(directed: Directed) -> None:
    image: bytes = directed_image((halt_inst(),),
                                  vectors = {RESET_VECTOR: set_inst(GpReg.RA, 0x5A)})
    state: MisaState = directed.seed(image, pc = RESET_VECTOR, cntxt = CntxtField.EN_IR)

    states: list = directed.resume(state, image, interrupts = (1,))
    entry: MisaState = expect_fault(states, FaultKind.PC_OVERFLOW, at = RESET_VECTOR)

    assert handler_index(states, HANDLER_BASE) == 1, \
        "the overflow belongs to the instruction which completed, so it is taken first"
    assert entry.pend_ir and landing(states) == 1, \
        "and the interrupt which landed with it preempts the fault handler's first instruction"
    assert states[2].csrs["retir"] == HANDLER_BASE


def test_cx_23_an_interrupt_entry_leaves_cause_and_fault_alone(directed: Directed) -> None:
    marked_fault: int = 0xBEEF
    states: list = injected(directed, TAIL, csrs = {"cause": CAUSE_MARK, "fault": marked_fault})
    entry: MisaState = states[1]

    assert entry.pc == INTERRUPT_BASE
    assert entry.masked_csr("cause") == CAUSE_MARK and entry.csrs["fault"] == marked_fault


def test_cx_24_a_fault_inside_an_interrupt_context_keeps_the_context_and_the_mask(
        directed: Directed) -> None:
    blocks: dict = {INTERRUPT_BASE: (ILLEGAL_WORD,), HANDLER_BASE: (RETI_WORD,)}
    states: list = injected(directed, TAIL, blocks = blocks, interrupts = (1,))
    entry: MisaState = expect_fault(states, FaultKind.ILLEGAL, at = INTERRUPT_BASE)
    fault_index: int = handler_index(states, HANDLER_BASE)

    assert entry.in_ir and entry.en_ir, "the fault changes neither CNTXT.InIr nor CNTXT.EnIr"
    assert entry.pend_ir, "nor the CNTXT.PendIr the edge during the entry set again"
    assert states[fault_index + 1].pc == PROGRAM_BASE, \
        "the interrupt context masks it through the fault handler, which returns with RETI"
    assert landing(states[fault_index + 1:]) == 0, "and it is taken right after that return"
    assert handler_entries(states, INTERRUPT_BASE) == 2
    assert states[-1].halted


DISABLE_WORDS: tuple = (
    set_inst(GpReg.RC, 0xFF & ~CntxtField.EN_IR),
    rsr_inst(CsrReg.CNTXT, GpReg.RA, GpReg.RB),
    alu_inst(Op.AND, GpReg.RB, GpReg.RB, GpReg.RC),
    wsr_inst(CsrReg.CNTXT, GpReg.RA, GpReg.RB)
)
DISABLING: PinProgram = enabled(
    "disabling", "the read-modify-write sequence which clears CNTXT.EnIr",
    DISABLE_WORDS + (set_inst(GpReg.RD, 0x01), halt_inst(GpReg.RD)), len(DISABLE_WORDS) + 2
)
DISABLE_STEPS: tuple = tuple(range(ENABLED + 1, ENABLED + len(DISABLE_WORDS) + 1))


@mark.parametrize("step", DISABLE_STEPS, ids = program_label)
def test_cx_25_the_read_modify_write_disable_sequence_loses_no_interrupt(directed: Directed,
                                                                         step: int) -> None:
    program: PinProgram = DISABLING
    states: list = directed.run(program.image(), steps = program.limit(), interrupts = (step,))
    final: MisaState = states[-1]
    taken: int = handler_entries(states, INTERRUPT_BASE)

    assert taken + final.pend_ir == 1, \
        "an edge anywhere in the sequence is either taken once or still pending at the end"
    assert taken == int(step < DISABLE_STEPS[-1]), \
        "it is taken unless it lands after the WSR, which has masked it"
    assert not final.en_ir and not final.in_ir, \
        "the sequence clears CNTXT.EnIr whether or not the handler ran inside it"
    assert final.halted


def test_cx_26_a_return_from_a_syscall_inside_an_interrupt_context_faults(
        directed: Directed) -> None:
    states: list = injected(directed, TAIL, blocks = {INTERRUPT_BASE: (RETS_WORD,)},
                            cntxt = PENDING | CntxtField.IN_SC, csrs = {"retsc": SECOND_BASE})

    assert states[1].pc == INTERRUPT_BASE and states[1].in_sc and states[1].in_ir
    expect_fault(states, FaultKind.IMPROPER_RETURN, 0b11 | (CsrReg.RETSC << 4),
                 at = INTERRUPT_BASE)


def test_cx_27_writing_extns_leaves_cntxt_and_re_enabling_takes_the_retained_interrupt(
        directed: Directed) -> None:
    retained: int = PENDING | CntxtField.IN_SC | CntxtField.RING_SC | flags_ir(SAVED_FLAGS)
    words: tuple = (
        csr_write_words(CsrReg.EXTNS, Extn.DYNAMICHW)
        + csr_write_words(CsrReg.EXTNS, DEFAULT_EXTNS)
    )
    states: list = injected(directed, words + TAIL, extns = NO_INTERRUPT, cntxt = retained)

    assert all(state.csrs["cntxt"] == retained for state in states[:len(words) + 1]), \
        "neither write to EXTNS changes CNTXT, including the CNTXT.PendIr held while disabled"
    assert landing(states) == len(words), \
        "and the pending interrupt is taken right after the write which enables the extension"


def test_cx_29_an_unreadable_fault_vector_after_an_unreadable_interrupt_vector_halts(
        directed: Directed) -> None:
    memmap: MemMap = memmap_with((
        (INTERRUPT_VECTOR, INTERRUPT_VECTOR + 1, None), (FAULT_VECTOR, FAULT_VECTOR + 1, None)
    ))
    states: list = injected(directed, TAIL, memmap = memmap)
    final: MisaState = states[-1]

    assert final.halted, "the interrupt's vector fault double faults"
    assert handler_entries(states, INTERRUPT_BASE) == handler_entries(states, HANDLER_BASE) == 0
    assert final.csrs["fault"] == FAULT_VECTOR
    assert not final.pend_ir, "and the interrupt was discarded with the failed entry"
    assert not final.in_ir and final.csrs["retir"] == 0x0000


def test_cx_30_a_cntxt_write_which_overflows_keeps_its_value_under_the_fault(
        directed: Directed) -> None:
    written: int = CntxtField.RING | CntxtField.EN_IR | flags_ir(WRITTEN_FLAGS)
    image: bytes = directed_image(
        (halt_inst(),), vectors = {RESET_VECTOR: wsr_inst(CsrReg.CNTXT, GpReg.RA, GpReg.RB)}
    )
    state: MisaState = directed.seed(image, pc = RESET_VECTOR, cntxt = CntxtField.PEND_IR,
                                     regs = {GpReg.RA: written >> 8, GpReg.RB: written & 0xFF})

    states: list = directed.resume(state, image)
    entry: MisaState = expect_fault(states, FaultKind.PC_OVERFLOW, at = RESET_VECTOR)
    kept: int = cntxt_merge(CntxtField.PEND_IR, written, DEFAULT_EXTNS)

    assert entry.csrs["cntxt"] == kept & ~CntxtField.RING, \
        "the write is kept, and the fault clears the ring bit of the value it wrote"
    assert landing(states) == 1, \
        "the EnIr it set lets the pending interrupt preempt the fault handler's first instruction"
    assert states[2].csrs["retir"] == HANDLER_BASE


def test_cx_32_a_cntxt_read_sees_pend_ir_as_of_its_own_boundary(directed: Directed) -> None:
    words: tuple = (
        rsr_inst(CsrReg.CNTXT, GpReg.RA, GpReg.RB), rsr_inst(CsrReg.CNTXT, GpReg.RC, GpReg.RD),
        halt_inst()
    )
    states: list = directed.run(directed_image(words), interrupts = (1,))
    final: MisaState = states[-1]

    assert states[1].pend_ir, "the edge lands during the first read"
    assert final.gp_regs[GpReg.RB] & CntxtField.PEND_IR == 0, \
        "which reads CNTXT.PendIr as it stood at its own boundary"
    assert final.gp_regs[GpReg.RD] & CntxtField.PEND_IR, "and the second read sees it set"


def test_cx_32_a_jump_through_cntxt_sees_pend_ir_as_of_its_own_boundary(
        directed: Directed) -> None:
    states: list = directed.run(directed_image((jmp_csr_inst(CmpFlag.ALWAYS, CsrReg.CNTXT),)),
                                interrupts = (1,))

    assert states[1].pend_ir
    assert states[1].pc == 0x0000, \
        "the jump went to CNTXT as of its boundary, before the edge set CNTXT.PendIr"
    assert states[-1].halted


INTTEST: str = "inttest"
INTTEST_LIMIT: int = 1000
INTTEST_EXTNS: int = Extn.INTERRUPT

INTTEST_ENABLED: int = 9
INTTEST_STEPS: tuple = (0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 20, 40)


def inttest_handler() -> int:
    image: bytes = bringup_image(INTTEST)
    return image[INTERRUPT_VECTOR] | (image[INTERRUPT_VECTOR + 1] << 8)


@mark.parametrize("step", INTTEST_STEPS, ids = program_label)
def test_inttest_reports_what_the_pin_gave_it(directed: Directed, bringup_memmap: MemMap,
                                              codes: dict, step: int) -> None:
    result: RunResult = directed.journal(bringup_image(INTTEST), bringup_memmap,
                                         steps = INTTEST_LIMIT, extns = INTTEST_EXTNS,
                                         pin = pin_schedule((step,)))

    expect_finish(INTTEST, codes["INTTEST_SUCCESS"], result.states, codes)


@mark.parametrize("step", INTTEST_STEPS, ids = program_label)
def test_inttest_runs_in_lockstep_with_the_pin_driven(directed: Directed, bringup_memmap: MemMap,
                                                      step: int) -> None:
    handler: int = inttest_handler()
    states: list = directed.run(bringup_image(INTTEST), bringup_memmap, steps = INTTEST_LIMIT,
                                extns = INTTEST_EXTNS, interrupts = (step,))

    assert landing(states, handler) == max(step, INTTEST_ENABLED)
    assert handler_entries(states, handler) == 1
    assert states[-1].halted
