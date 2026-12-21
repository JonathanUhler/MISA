import os
from pathlib import Path
from random import Random
import re
import shutil
import subprocess
from subprocess import CompletedProcess

from misa_hw.grammar import FaultKind, GpReg, Op

from memory import MEMORY_SIZE
from state import MisaState


REPO_ROOT: Path = Path(__file__).resolve().parents[2]
INSTALL_DIR: Path = REPO_ROOT / "install"
BRINGUP_DIR: Path = REPO_ROOT / "programs" / "bringup"
BRINGUP_BIN: Path = BRINGUP_DIR / "bin"
BRINGUP_MEMMAP: Path = BRINGUP_DIR / "common" / "memmap.ld"
BRINGUP_CODES: Path = BRINGUP_DIR / "common" / "finishtest.h"

ASSEMBLER: str = "misa-as"
MAKE: str = "make"
MACRO: re.Pattern = re.compile(r"#macro\s+([A-Za-z_][A-Za-z0-9_]*)\s+(\S+)\s*#endm")

FAULT_TAG: str = "FAULT_TAG"

INTTEST_PIN_STEP: int = 20

HALT_WORD: int = 0x0000

VECTOR_TABLE_LO: int = 0xFFF0
INTERRUPT_VECTOR: int = 0xFFF8
SYSCALL_VECTOR: int = 0xFFFA
FAULT_VECTOR: int = 0xFFFC
RESET_VECTOR: int = 0xFFFE

PROGRAM_BASE: int = 0xC000
PAGE_SIZE: int = 0x0100

SYSCALL_BIT: int = 1 << 15
JMP_CSR_BIT: int = 1 << 15
JRI_BIT: int = 1 << 15

JRI_MIN_IMM: int = -0x80
JRI_MAX_IMM: int = 0x7F


def instruction(op: int, n1: int = 0, high: int = 0) -> int:
    return (op & 0xF) | ((n1 & 0xF) << 4) | ((high & 0xFF) << 8)


def nibbles(op: int, n1: int = 0, n2: int = 0, n3: int = 0) -> int:
    return instruction(op, n1, (n2 & 0xF) | ((n3 & 0xF) << 4))


def word_bytes(word: int) -> bytes:
    return bytes((word & 0xFF, (word >> 8) & 0xFF))


def encode(op: int, n1: int, rest: int = 0) -> bytes:
    return word_bytes(instruction(op, n1, rest))


def patched(image: bytes, addr: int, *words: bytes) -> bytes:
    buffer: bytearray = bytearray(image)
    for index, word in enumerate(words):
        buffer[addr + 2 * index:addr + 2 * index + 2] = word
    return bytes(buffer)


def alu_inst(op: int, rd: int, rs1: int, rs2: int) -> int:
    return nibbles(op, rd, rs1, rs2)


def rrc_inst(rd: int, rs: int, reserved: int = 0) -> int:
    return nibbles(Op.RRC, rd, rs, reserved)


def set_inst(rd: int, imm: int) -> int:
    return instruction(Op.SET, rd, imm)


def load_inst(rd: int, rsb: int, imm: int) -> int:
    return nibbles(Op.LD, rd, rsb, imm)


def store_inst(rs: int, rsb: int, imm: int) -> int:
    return nibbles(Op.ST, rs, rsb, imm)


def rsr_inst(csr: int, rs1: int, rs2: int) -> int:
    return nibbles(Op.RSR, rs1, rs2, csr)


def wsr_inst(csr: int, rs1: int, rs2: int) -> int:
    return nibbles(Op.WSR, rs1, rs2, csr)


def jal_inst(cmp_flag: int, rs1: int, rs2: int) -> int:
    return nibbles(Op.JAL, rs1, rs2, cmp_flag & 0b111)


def jri_inst(cmp_flag: int, imm: int) -> int:
    return nibbles(Op.JAL, imm, imm >> 4, cmp_flag & 0b111) | JRI_BIT


def jri_to(cmp_flag: int, at: int, target: int) -> int:
    distance: int = target - at
    if (distance % 2) or not (2 * JRI_MIN_IMM <= distance <= 2 * JRI_MAX_IMM):
        raise ValueError(f"a JRI at {at:#06x} cannot reach {target:#06x}")
    return jri_inst(cmp_flag, distance // 2)


def jmp_inst(cmp_flag: int, rs1: int, rs2: int) -> int:
    return nibbles(Op.JMP, rs1, rs2, cmp_flag & 0b111)


def jmp_csr_inst(cmp_flag: int, csr: int, reserved: int = 0) -> int:
    return nibbles(Op.JMP, csr, reserved, cmp_flag & 0b111) | JMP_CSR_BIT


def halt_inst(rs: int = GpReg.R0, reserved: int = 0) -> int:
    return instruction(Op.HALT, rs, reserved & 0x7F)


def syscall_inst(rs: int = GpReg.R0, reserved: int = 0) -> int:
    return halt_inst(rs, reserved) | SYSCALL_BIT


def cause_word(kind: int, status: int = 0x00) -> int:
    return (kind & 0x3F) | ((status & 0xFF) << 8)


def cause_reason(cause: int) -> int:
    return cause & 0b111


def cause_type(cause: int) -> int:
    return (cause >> 3) & 0b111


def cause_reserved(cause: int) -> int:
    return (cause >> 6) & 0b11


def cause_kind(cause: int) -> int:
    return cause_reason(cause) | (cause_type(cause) << 3)


def cause_status(cause: int) -> int:
    return (cause >> 8) & 0xFF


def flags_word(z: int, c: int, n: int, v: int) -> int:
    return (z & 1) | ((c & 1) << 1) | ((n & 1) << 2) | ((v & 1) << 3)


def mpu_region(base: int, size: int, index: int, caps: int) -> int:
    return ((base & 0xFF) << 8) | ((size & 0b111) << 5) | ((index & 0b11) << 3) | (caps & 0b111)


def mpu_pages(base: int, size: int) -> range:
    first: int = (base >> size) << size
    return range(first, first + (1 << size))


def csr_write_words(csr: int, value: int) -> tuple:
    return (
        set_inst(GpReg.RSCRATCH0, (value >> 8) & 0xFF),
        set_inst(GpReg.RSCRATCH1, value & 0xFF),
        wsr_inst(csr, GpReg.RSCRATCH0, GpReg.RSCRATCH1)
    )


def filled_memory(fill: int = HALT_WORD) -> bytearray:
    if ((fill & 0xFFFF) != fill):
        raise ValueError(f"fill word {fill:#x} is not 16 bits")
    return bytearray(word_bytes(fill) * (MEMORY_SIZE // 2))


def patterned_memory() -> bytearray:
    return bytearray((addr ^ (addr >> 8)) & 0xFF for addr in range(MEMORY_SIZE))


def random_memory(seed: int) -> bytearray:
    return bytearray(Random(seed).randbytes(MEMORY_SIZE))


def block_image(blocks: dict, vectors: dict = None, memory: bytearray = None,
                data: dict = None) -> bytes:
    image: bytearray = filled_memory() if (memory is None) else memory
    if (len(image) != MEMORY_SIZE):
        raise ValueError(f"the image is {len(image)} bytes, expected {MEMORY_SIZE}")

    for addr, words in blocks.items():
        if (addr % 2):
            raise ValueError(f"the block at {addr:#06x} is not instruction aligned")
        if (addr + 2 * len(words) > MEMORY_SIZE):
            raise ValueError(f"the block at {addr:#06x} does not fit in memory")
        for index, word in enumerate(words):
            image[addr + 2 * index:addr + 2 * index + 2] = word_bytes(word)

    for addr, datum in (data or {}).items():
        if (addr + len(datum) > MEMORY_SIZE):
            raise ValueError(f"the {len(datum)} bytes at {addr:#06x} do not fit in memory")
        image[addr:addr + len(datum)] = datum

    for addr, target in (vectors or {}).items():
        if (not (VECTOR_TABLE_LO <= addr < MEMORY_SIZE)) or (addr % 2):
            raise ValueError(f"{addr:#06x} is not a vector of the reset vector table")
        image[addr:addr + 2] = word_bytes(target)

    return bytes(image)


def addr_of(index: int, base: int = PROGRAM_BASE) -> int:
    return base + 2 * index


def macro_values(text: str) -> dict:
    return {name: int(value, 0) for name, value in MACRO.findall(text)}


def finish_codes() -> dict:
    return macro_values(BRINGUP_CODES.read_text(encoding = "utf-8"))


def describe_finish(code: int, codes: dict) -> str:
    if (code & codes[FAULT_TAG]):
        kind: int = code & ~codes[FAULT_TAG]
        named: str = FaultKind(kind).name if (kind in tuple(FaultKind)) else "an unassigned cause"
        return f"{code:#04x}, the fault handler reporting {named}"

    names: tuple = tuple(sorted(name for name, value in codes.items() if (value == code)))
    return f"{code:#04x} ({names[0] if (names) else 'which finishtest.h does not name'})"


def expect_finish(name: str, expected: int, states: list, codes: dict) -> MisaState:
    final: MisaState = states[-1]

    assert final.halted, (
        f"{name} did not halt in {len(states) - 1} instructions; it reached pc="
        f"{final.pc:#06x} with cause={final.masked_csr('cause'):#06x}"
    )

    cause: int = final.masked_csr("cause")
    assert cause_kind(cause) == FaultKind.HALT, (
        f"{name} halted with cause={cause:#06x}, whose reason and type are not those of a HALT "
        f"instruction; only a HALT can halt the processor"
    )
    assert cause_status(cause) == expected, (
        f"{name} finished with {describe_finish(cause_status(cause), codes)} where it passes with "
        f"{describe_finish(expected, codes)}"
    )
    return final


def bringup_names() -> tuple:
    return tuple(sorted(path.stem for path in BRINGUP_DIR.glob("*.S")))


def bringup_image(name: str) -> bytes:
    return (BRINGUP_BIN / f"{name}.bin").read_bytes()


def toolchain_env() -> dict:
    if (not shutil.which(MAKE)):
        return None

    path: str = os.environ.get("PATH", "")
    if (not shutil.which(ASSEMBLER)):
        if (not (INSTALL_DIR / ASSEMBLER).is_file()):
            return None
        path = f"{INSTALL_DIR}{os.pathsep}{path}"

    return {**os.environ, "PATH": path}


def rebuild_bringup(scratch: Path) -> dict:
    env: dict = toolchain_env()
    if (env is None):
        raise FileNotFoundError(
            f"cannot rebuild the bringup programs: {MAKE} and {ASSEMBLER} both have to be "
            f"available, and {ASSEMBLER} was not on PATH or in {INSTALL_DIR}"
        )

    tree: Path = scratch / BRINGUP_DIR.name
    shutil.copytree(BRINGUP_DIR, tree, ignore = shutil.ignore_patterns(BRINGUP_BIN.name))

    result: CompletedProcess = subprocess.run(
        [MAKE, "-C", str(tree)], capture_output = True, env = env
    )
    if (result.returncode != 0):
        detail: str = result.stderr.decode("utf-8", errors = "replace").strip()
        raise RuntimeError(f"{MAKE} exited {result.returncode} in {tree}: {detail}")

    built: Path = tree / BRINGUP_BIN.name
    return {path.stem: path.read_bytes() for path in sorted(built.glob("*.bin"))}
