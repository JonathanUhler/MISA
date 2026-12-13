#!/usr/bin/python3


"""
The simulator state misa-db reads from and writes back to misa-spec.

Author: Jonathan Uhler
"""


import base64
import binascii
from dataclasses import dataclass, fields
from enum import IntEnum, StrEnum
from typing import Any, ClassVar
from misa_cli.helpers import parse_int
from misa_cli.misa_db.checked import Checked, CheckedRecord, StateArray, StateTypes


class StateSection(StrEnum):
    SPECIAL = "special"
    REGISTERS = "registers"
    CAPS = "caps"
    MPU = "mpu"
    WRITES = "writes"


class CntxtField(IntEnum):
    RING     = 0x0001
    EN_IR    = 0x0002
    PEND_IR  = 0x0004
    FLAGS_IR = 0x0F00
    RING_IR  = 0x1000
    IN_IR    = 0x2000
    RING_SC  = 0x4000
    IN_SC    = 0x8000


    @property
    def shift(self) -> int:
        return (self.value & -self.value).bit_length() - 1


    @property
    def width(self) -> int:
        return (self.value >> self.shift).bit_length()


    @property
    def label(self) -> str:
        return "".join(part.capitalize() for part in self.name.split("_"))


@dataclass
class StateSpecial(CheckedRecord):
    saddr: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    raddr: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    flags: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    cause: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    extns: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    fault: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    retsc: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    retir: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    rscir: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    mpucf: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    cntxt: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)


    def cntxt_field(self, field: CntxtField) -> int:
        return (self.cntxt & field) >> field.shift


@dataclass
class StateRegisters(CheckedRecord):
    r0:        int = Checked(StateTypes.hardwired(0x00), 0x00)
    ra:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rb:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rc:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rd:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    re:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rf:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    ru:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rv:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rw:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rx:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    ry:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rz:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rt:        int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rscratch0: int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)
    rscratch1: int = Checked(StateTypes.integer(0x00, 0xFF), 0x00)


@dataclass
class State(CheckedRecord):

    SCALAR_FIELDS: ClassVar[tuple] = ("halted", "pc")

    NAME_COLUMN: ClassVar[int] = 12
    SECTION_KEYS: ClassVar[frozenset] = frozenset(StateSection)

    halted: bool = Checked(StateTypes.boolean, False)
    pc: int      = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)

    special: StateSpecial = Checked(
        StateTypes.record(StateSpecial, "use specific special register names instead"),
        factory = StateSpecial
    )
    registers: StateRegisters = Checked(
        StateTypes.record(StateRegisters, "use specific general-purpose register names instead"),
        factory = StateRegisters
    )

    caps: StateArray   = Checked(StateTypes.container("caps"), factory = StateArray.make_caps)
    mpu: StateArray    = Checked(StateTypes.container("mpu"), factory = StateArray.make_mpu)
    memory: StateArray = Checked(StateTypes.container("memory"), factory = StateArray.make_memory)


    def serialize(self) -> str:
        lines: list = [self._format_scalar(name, getattr(self, name))
                       for name in self.SCALAR_FIELDS]

        lines.append("special:")
        lines += [f"  {f.name} : {getattr(self.special, f.name):#06x}"
                  for f in fields(self.special)]

        lines.append("registers:")
        lines += [f"  {f.name} : {getattr(self.registers, f.name):#04x}"
                  for f in fields(self.registers)]

        lines.append("caps:")
        lines += [f"  {low:#06x} - {high:#06x} : {permissions}"
                  for low, high, permissions in self.caps.runs() if permissions is not None]

        lines.append("mpu:")
        lines += [f"  {index} : {value:#06x}" for index, value in enumerate(self.mpu)]

        lines.append(f"memory: {base64.b64encode(bytes(self.memory.store)).decode('ascii')}")
        return "\n".join(lines) + "\n"


    def snapshot(self) -> tuple:
        return (
            tuple(getattr(self, name) for name in self.SCALAR_FIELDS),
            tuple(getattr(self.special, f.name) for f in fields(self.special)),
            tuple(getattr(self.registers, f.name) for f in fields(self.registers)),
            tuple(self.mpu.store),
            tuple(self.caps.store),
            bytes(self.memory.store)
        )


    def deserialize(self, string: str) -> list:
        section: StateSection | None = None
        writes: list = []

        for number, raw in enumerate(string.splitlines(), start = 1):
            line: str = raw.strip()
            if (len(line) == 0):
                continue

            key, colon, value = line.partition(":")
            key, value = key.strip(), value.strip()
            try:
                if (set(line) == {"-"}):
                    raise ValueError(f"'{line}' separates the records of a trace, which must be "
                                     f"split apart before a record can be read")
                if (len(colon) == 0):
                    raise ValueError(f"'{line}' is not a 'key : value' pair")

                if (key in self.SECTION_KEYS and len(value) == 0):
                    section = StateSection(key)
                    if (section == StateSection.CAPS):
                        self.caps[:] = None
                elif (key == "memory"):
                    self.memory[:] = self._decode_memory(value)
                elif (section is None):
                    setattr(self, key, value)
                elif (section == StateSection.SPECIAL):
                    setattr(self.special, key, value)
                elif (section == StateSection.REGISTERS):
                    setattr(self.registers, key, value)
                elif (section == StateSection.CAPS):
                    low, high = self._parse_caps_range(key)
                    self.caps[low : high + 1] = value
                elif (section == StateSection.MPU):
                    self.mpu[key] = value
                else:
                    self.memory[key] = value
                    writes.append(parse_int(key))
            except ValueError as e:
                raise ValueError(f"line {number}: {e}") from e

        return writes


    @staticmethod
    def _format_scalar(name: str, value: Any) -> str:
        rendered: str = str(value).lower() if isinstance(value, bool) else f"{value:#06x}"
        return f"{name:<{State.NAME_COLUMN}}: {rendered}"


    @staticmethod
    def _parse_caps_range(key: str) -> (int, int):
        bounds: list = key.split("-")
        if (len(bounds) != 2):
            raise ValueError(f"'{key}' is not a '<low> - <high>' address range")
        return (parse_int(bounds[0]), parse_int(bounds[1]))


    def _decode_memory(self, value: str) -> bytes:
        try:
            payload: bytes = base64.b64decode(value, validate = True)
        except binascii.Error as e:
            raise ValueError(f"memory is not valid base64 ({e})") from e

        address_space: int = len(self.memory)
        return payload[:address_space].ljust(address_space, b"\x00")
