from dataclasses import dataclass

from pytest import CaptureFixture, mark

from misa_hw.grammar import CmpFlag, CntxtField, CsrReg, FaultKind, GpReg, Op
from misa_hw.qspi_controller import TCEM_PRESETS, ReadDelay

from compare import describe_cause, handler_index
from generators import (
    DEFAULT_EXTNS, HANDLER_BASE, ILLEGAL_WORD, INTERRUPT_BASE, INTERRUPTS_ENABLED, POP_OFFSET,
    PUSH_OFFSET, RETI_WORD, RETS_WORD, STACK_PAIR, SYSCALL_BASE, USER_MODE_WORDS, directed_image
)
from memory import MEMORY_SIZE, MemMap
from programs import (
    JRI_MIN_IMM, PROGRAM_BASE, RESET_VECTOR, VECTOR_TABLE_LO, addr_of, alu_inst, block_image,
    cause_kind, csr_write_words, halt_inst, jal_inst, jmp_csr_inst, jmp_inst, jri_inst, load_inst,
    rrc_inst, rsr_inst, set_inst, store_inst, syscall_inst, wsr_inst
)
from state import MisaState
from target import Board, RunResult, TopTarget, pin_for_step


DATA_ADDR: int = 0x8000
STREAM_LENGTH: int = 64
STREAM_WARMUP: int = 8
COLUMN_WIDTH: int = 7

TRIGGER_ADDR: int = PROGRAM_BASE + 0x80
TOP_WORD: int = MEMORY_SIZE - 1
LOW_WORD: int = 0x0010

SADDR_WORDS: tuple = csr_write_words(CsrReg.SADDR, DATA_ADDR)


def pair_words(high: int, value: int) -> tuple:
    return (set_inst(high, value >> 8), set_inst(high + 1, value & 0xFF))


@dataclass(frozen = True)
class Stream:
    label: str
    word: int
    loop: bool = False
    setup: tuple = ()


STREAMS: tuple = (
    Stream("ADD", alu_inst(Op.ADD, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("ADC", alu_inst(Op.ADC, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("SUB", alu_inst(Op.SUB, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("SBB", alu_inst(Op.SBB, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("AND", alu_inst(Op.AND, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("OR",  alu_inst(Op.OR,  GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("XOR", alu_inst(Op.XOR, GpReg.RD, GpReg.RE, GpReg.RF)),
    Stream("RRC", rrc_inst(GpReg.RD, GpReg.RE)),
    Stream("SET", set_inst(GpReg.RD, 0x12)),
    Stream("LD",  load_inst(GpReg.RD, GpReg.RB, 0)),
    Stream("ST",  store_inst(GpReg.RD, GpReg.RB, 0)),
    Stream("POP", load_inst(GpReg.RD, STACK_PAIR, POP_OFFSET), setup = SADDR_WORDS),
    Stream("PUSH", store_inst(GpReg.RD, STACK_PAIR, PUSH_OFFSET), setup = SADDR_WORDS),
    Stream("RSR", rsr_inst(CsrReg.FLAGS, GpReg.RD, GpReg.RE)),
    Stream("WSR", wsr_inst(CsrReg.FLAGS, GpReg.RD, GpReg.RE)),
    Stream("JMP-T", jmp_inst(CmpFlag.ALWAYS, GpReg.RU, GpReg.RV), loop = True),
    Stream("JMP-N", jmp_inst(CmpFlag.EQUAL, GpReg.RU, GpReg.RV)),
    Stream("JAL-T", jal_inst(CmpFlag.ALWAYS, GpReg.RU, GpReg.RV), loop = True),
    Stream("JAL-N", jal_inst(CmpFlag.EQUAL, GpReg.RU, GpReg.RV)),
    Stream("JRI-T", jri_inst(CmpFlag.ALWAYS, 0), loop = True),
    Stream("JRI-N", jri_inst(CmpFlag.EQUAL, 0))
)


@dataclass(frozen = True)
class Trap:
    label: str
    handler: int
    kind: FaultKind
    trigger: int = None
    setup: tuple = ()
    target: int = TRIGGER_ADDR
    interrupt: bool = False


SYSCALL_TRAP: Trap = Trap("SYSCALL", SYSCALL_BASE, FaultKind.HALT, syscall_inst())
INTERRUPT_TRAP: Trap = Trap(
    "INTR", INTERRUPT_BASE, None, alu_inst(Op.ADD, GpReg.RD, GpReg.RE, GpReg.RF),
    csr_write_words(CsrReg.CNTXT, INTERRUPTS_ENABLED), interrupt = True
)

TRAPS: tuple = (
    Trap("ILLEGAL", HANDLER_BASE, FaultKind.ILLEGAL, ILLEGAL_WORD),
    Trap("PRIV-IN", HANDLER_BASE, FaultKind.PRIV_INSTRUCTION, halt_inst(), USER_MODE_WORDS),
    Trap("ADDR-OV", HANDLER_BASE, FaultKind.ADDR_OVERFLOW, load_inst(GpReg.RD, GpReg.RB, 1),
         pair_words(GpReg.RB, TOP_WORD)),
    Trap("JRI-OV", HANDLER_BASE, FaultKind.ADDR_OVERFLOW, jri_inst(CmpFlag.ALWAYS, JRI_MIN_IMM),
         target = LOW_WORD),
    Trap("PC-OV", HANDLER_BASE, FaultKind.PC_OVERFLOW, target = TOP_WORD),
    Trap("PRIV-AC", HANDLER_BASE, FaultKind.PRIV_ACCESS, load_inst(GpReg.RD, GpReg.RB, 0),
         pair_words(GpReg.RB, DATA_ADDR) + USER_MODE_WORDS),
    Trap("VEC-WR", HANDLER_BASE, FaultKind.VECTOR_WRITE, store_inst(GpReg.RD, GpReg.RB, 0),
         pair_words(GpReg.RB, VECTOR_TABLE_LO)),
    Trap("IMP-RT", HANDLER_BASE, FaultKind.IMPROPER_RETURN, RETS_WORD),
    Trap("COND-RT", HANDLER_BASE, FaultKind.COND_RETURN,
         jmp_csr_inst(CmpFlag.EQUAL, CsrReg.RETSC)),
    Trap("IMP-SC", HANDLER_BASE, FaultKind.IMPROPER_SYSCALL, syscall_inst(),
         csr_write_words(CsrReg.CNTXT, CntxtField.IN_SC)),
    SYSCALL_TRAP,
    INTERRUPT_TRAP
)


@dataclass(frozen = True)
class Return:
    label: str
    trap: Trap
    word: int
    resume: int


RETURNS: tuple = (
    Return("RETS", SYSCALL_TRAP, RETS_WORD, addr_of(1, TRIGGER_ADDR)),
    Return("RETI", INTERRUPT_TRAP, RETI_WORD, TRIGGER_ADDR)
)


def boundary_cycles(result: RunResult) -> list:
    cycles: list = list(result.boundary_cycles)
    if (result.halted):
        cycles.append(result.cycles)
    return cycles


def cycles_per_instruction(result: RunResult, first: int, last: int) -> float:
    cycles: list = boundary_cycles(result)
    return (cycles[last] - cycles[first]) / (last - first)


def stream_image(stream: Stream) -> tuple:
    setup: tuple = pair_words(GpReg.RB, DATA_ADDR) + (
        set_inst(GpReg.RE, 0x01), set_inst(GpReg.RF, 0x02)
    ) + stream.setup
    prologue: tuple = setup + pair_words(GpReg.RU, addr_of(len(setup) + 2))
    body: tuple = (stream.word,) if (stream.loop) \
        else (stream.word,) * STREAM_LENGTH + (halt_inst(),)
    image: bytes = block_image(
        {PROGRAM_BASE: prologue + body}, vectors = {RESET_VECTOR: PROGRAM_BASE}
    )
    return (image, len(prologue))


def measure_stream(target: TopTarget, board: Board, everything: MemMap, stream: Stream) -> float:
    image, prologue = stream_image(stream)
    last: int = prologue + STREAM_LENGTH
    result: RunResult = target.run(image, None, last, (), everything,
                                   reset_extns = DEFAULT_EXTNS, board = board)

    final: MisaState = result.states[-1]
    expected: int = addr_of(prologue) if (stream.loop) else addr_of(last)
    assert final.pc == expected, (
        f"the {stream.label} stream ended at pc={final.pc:#06x} rather than {expected:#06x}, so it "
        f"left its stream and its timing is not that of the instruction"
    )
    return cycles_per_instruction(result, prologue + STREAM_WARMUP, last)


def trap_image(trap: Trap, handler: tuple) -> tuple:
    prologue: tuple = trap.setup + pair_words(GpReg.RU, trap.target) + (
        jmp_inst(CmpFlag.ALWAYS, GpReg.RU, GpReg.RV),
    )
    blocks: dict = {trap.handler: handler}
    if (trap.trigger is not None):
        blocks[trap.target] = (trap.trigger,)
    return (directed_image(prologue, blocks = blocks), len(prologue))


def run_trap(target: TopTarget, board: Board, everything: MemMap, trap: Trap,
             handler: tuple = ()) -> (RunResult, int):
    image, raised = trap_image(trap, handler)
    pin: tuple = (pin_for_step(raised),) if (trap.interrupt) else ()
    result: RunResult = target.run(image, None, None, pin, everything,
                                   reset_extns = DEFAULT_EXTNS, board = board)

    entry: int = handler_index(result.states, trap.handler)
    source: MisaState = result.states[entry - 1]
    assert source.pc == trap.target, (
        f"the {trap.label} trap entered its handler from pc={source.pc:#06x} rather than "
        f"{trap.target:#06x}, so the cycles before the handler are not those of the trap"
    )
    cause: int = result.states[entry].masked_csr("cause")
    assert (trap.kind is None) or (cause_kind(cause) == trap.kind), (
        f"the {trap.label} trap entered its handler with CAUSE {describe_cause(cause)} rather "
        f"than {trap.kind.name}, so it measured a different trap"
    )
    return (result, entry)


def measure_trap(target: TopTarget, board: Board, everything: MemMap, trap: Trap) -> int:
    result, entry = run_trap(target, board, everything, trap)
    cycles: list = boundary_cycles(result)
    return cycles[entry] - cycles[entry - 1]


def measure_return(target: TopTarget, board: Board, everything: MemMap, ret: Return) -> int:
    result, entry = run_trap(target, board, everything, ret.trap, (ret.word,))
    resumed: MisaState = result.states[entry + 1]
    assert resumed.pc == ret.resume, (
        f"{ret.label} at the head of the {ret.trap.label} handler went on to pc={resumed.pc:#06x} "
        f"rather than {ret.resume:#06x}, so the cycles after it are not those of the return"
    )

    cycles: list = boundary_cycles(result)
    return cycles[entry + 1] - cycles[entry]


def sweep(everything: MemMap, measure: object, items: tuple) -> list:
    targets: dict = {}
    rows: list = []
    for preset, periods in enumerate(TCEM_PRESETS):
        for delay in sorted(ReadDelay, key = lambda setting: setting.cycles()):
            if (delay.cycles() not in targets):
                targets[delay.cycles()] = TopTarget(round_trip = delay.cycles())
            target: TopTarget = targets[delay.cycles()]

            measured: list = []
            for item in items:
                board: Board = Board(read_delay = delay, tcem_preset = preset)
                measured.append(measure(target, board, everything, item))
            rows.append((periods, delay, measured))
    return rows


def table(title: str, labels: tuple, rows: list, spec: str) -> str:
    widths: tuple = tuple(max(COLUMN_WIDTH, len(label) + 1) for label in labels)
    lines: list = [
        title,
        "",
        "tCEM delay |" + "".join(f"{label:>{width}}" for label, width in zip(labels, widths)),
        "-----------+" + "-" * sum(widths)
    ]
    for periods, delay, measured in rows:
        lines.append(f"{periods:>4} {'+' + str(delay.cycles()):>5} |" + "".join(
            f"{value:>{width}{spec}}" for value, width in zip(measured, widths)
        ))
    return "\n".join(lines)


@mark.diagnostic
def test_cpi_at_every_memory_setting(capsys: CaptureFixture, everything: MemMap) -> None:
    rows: list = sweep(everything, measure_stream, STREAMS)
    with capsys.disabled():
        print("\n\n" + table(
            "CPI of TtUmMisa on the QSPI Pmod model, in clock cycles per instruction",
            tuple(stream.label for stream in STREAMS), rows, ".2f"
        ))


@mark.diagnostic
def test_trap_cycles_at_every_memory_setting(capsys: CaptureFixture, everything: MemMap) -> None:
    rows: list = sweep(everything, measure_trap, TRAPS)
    with capsys.disabled():
        print("\n\n" + table(
            "Trap entry of TtUmMisa on the QSPI Pmod model, in clock cycles from the boundary the "
            "trap is taken at to the first boundary of its handler",
            tuple(trap.label for trap in TRAPS), rows, "d"
        ))


@mark.diagnostic
def test_return_cycles_at_every_memory_setting(capsys: CaptureFixture,
                                               everything: MemMap) -> None:
    rows: list = sweep(everything, measure_return, RETURNS)
    with capsys.disabled():
        print("\n\n" + table(
            "Trap return of TtUmMisa on the QSPI Pmod model, in clock cycles from the boundary of "
            "the return to the boundary of the instruction it returns to",
            tuple(ret.label for ret in RETURNS), rows, "d"
        ))
