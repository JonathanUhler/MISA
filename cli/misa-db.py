#!/usr/bin/python3


from argparse import ArgumentParser, Namespace
import base64
import binascii
import cmd
from dataclasses import dataclass, field, fields
from enum import StrEnum
import importlib.util
from importlib.machinery import ModuleSpec
import os
import re
import readline
import subprocess
from subprocess import CompletedProcess, Popen
from tempfile import TemporaryDirectory
from types import ModuleType
from typing import Any, Callable, ClassVar, Final, Iterator
from helpers import format_subprocess_output, get_extn_bits, SmartHelpFormatter


def parse_int(value: Any) -> int:
    if (isinstance(value, int) and not isinstance(value, bool)):
        return value
    try:
        return int(str(value), 0)
    except ValueError as e:
        raise ValueError(f"'{value}' is not an integer") from e


class StateTypes:

    @staticmethod
    def integer(minimum: int, maximum: int) -> Callable:
        def check_integer(value: Any) -> int:
            int_value: int = parse_int(value)
            if (minimum <= int_value <= maximum):
                return int_value
            raise ValueError(f"'{value}' is not between {minimum:#x} and {maximum:#x}")
        return check_integer


    @staticmethod
    def hardwired(constant: int) -> Callable:
        def check_hardwired(value: Any) -> int:
            if (parse_int(value) == constant):
                return constant
            raise ValueError(f"'{value}' is not writable, it is hardwired to {constant:#x}")
        return check_hardwired


    @staticmethod
    def boolean(value: Any) -> bool:
        if (isinstance(value, bool)):
            return value

        cleaned_value: str = str(value).strip().lower()
        if (cleaned_value == "true"):
            return True
        if (cleaned_value == "false"):
            return False
        raise ValueError(f"'{value}' is not a boolean")


    @staticmethod
    def permissions(value: Any) -> str | None:
        if (value is None):
            return None

        PERMISSION_FLAGS: Final = "rwx"
        cleaned_value: str = str(value).strip().lower()
        if (cleaned_value == "-"):
            return "-"
        if (len(cleaned_value) == 0 or any(c not in PERMISSION_FLAGS for c in cleaned_value)):
            raise ValueError(f"'{value}' is not a permission string ('r', 'w', 'x', or '-')")
        return "".join(c for c in PERMISSION_FLAGS if c in cleaned_value)


    @staticmethod
    def record(record_type: type, hint: str) -> Callable:
        def check_record(value: Any) -> Any:
            if (isinstance(value, record_type)):
                return value
            raise ValueError(f"cannot be assigned directly, {hint}")
        return check_record


    @staticmethod
    def container(name: str) -> Callable:
        def check_container(value: Any) -> "StateArray":
            if (isinstance(value, StateArray) and value.name == name):
                return value
            raise ValueError(f"cannot be assigned directly, use indexed/slice assignment "
                             f"({name}[...] = ...) instead")
        return check_container


ADDRESS_SPACE: Final = 0x10000


class StateArray:

    def __init__(self, name: str, length: int,
                 elem_type: Callable, fill: Any, packed: bool = False) -> None:
        self.name: str = name
        self.length: int = length
        self.elem_type: Callable = elem_type
        self.packed: bool = packed
        self.store: bytearray | list = \
            bytearray([fill]) * length if packed else [fill] * length


    @staticmethod
    def make_memory() -> "StateArray":
        return StateArray("memory", ADDRESS_SPACE, StateTypes.integer(0x00, 0xFF), 0x00,
                          packed = True)


    @staticmethod
    def make_mpu() -> "StateArray":
        return StateArray("mpu", 4, StateTypes.integer(0x0000, 0xFFFF), 0x0000)


    @staticmethod
    def make_caps() -> "StateArray":
        return StateArray("caps", ADDRESS_SPACE, StateTypes.permissions, "rwx")


    def offset(self, key: Any, limit: int) -> int:
        try:
            index: int = parse_int(key)
        except ValueError as e:
            raise ValueError(f"{self.name} cannot be indexed by {key!r} ({e})") from e

        if (not 0 <= index <= limit):
            raise ValueError(f"index {index:#x} is out of range for {self.name} "
                             f"({0:#x} to {limit:#x})")
        return index


    def element(self, where: str, value: Any) -> Any:
        try:
            return self.elem_type(value)
        except ValueError as e:
            raise ValueError(f"{self.name}[{where}]: {e}") from e


    def bounds(self, key: slice) -> (int, int):
        if (key.step is not None and key.step != 1):
            raise ValueError(f"{self.name} slices must be contiguous (step of 1)")

        start: int = 0 if key.start is None else self.offset(key.start, self.length - 1)
        stop: int = self.length if key.stop is None else self.offset(key.stop, self.length)
        if (stop < start):
            raise ValueError(f"{self.name} slice {start:#x} to {stop:#x} ends before it starts")
        return (start, stop)


    def __getitem__(self, key: Any) -> Any:
        if (isinstance(key, slice)):
            start, stop = self.bounds(key)
            return list(self.store[start : stop])
        return self.store[self.offset(key, self.length - 1)]


    def __setitem__(self, key: Any, value: Any) -> None:
        if (not isinstance(key, slice)):
            index: int = self.offset(key, self.length - 1)
            self.store[index] = self.element(f"{index:#x}", value)
            return

        start, stop = self.bounds(key)
        count: int = stop - start

        if (value is None or isinstance(value, (str, int, bool))):
            broadcast: Any = self.element(f"{start:#x}:{stop:#x}", value)
            self.store[start : stop] = \
                bytes([broadcast]) * count if self.packed else [broadcast] * count
            return

        if (self.packed and isinstance(value, (bytes, bytearray, memoryview))):
            if (len(value) != count):
                raise ValueError(f"{self.name} slice needs {count} values, found {len(value)}")
            try:
                self.store[start : stop] = value
            except ValueError as e:
                raise ValueError(f"{self.name}[{start:#x}:{stop:#x}]: {e}") from e
            return

        elements: list = \
            [self.element(f"{start + i:#x}", v) for i, v in enumerate(value)]
        if (len(elements) != count):
            raise ValueError(f"{self.name} slice needs {count} values, found {len(elements)}")
        self.store[start : stop] = bytes(elements) if self.packed else elements


    def runs(self) -> list:
        groups: list = []
        for index, value in enumerate(self.store):
            if (len(groups) > 0 and groups[-1][2] == value):
                groups[-1] = (groups[-1][0], index, value)
            else:
                groups.append((index, index, value))
        return groups


    def __len__(self) -> int:
        return self.length


    def __iter__(self) -> Any:
        return iter(self.store)


    def __eq__(self, other: Any) -> bool:
        if (not isinstance(other, StateArray)):
            return NotImplemented
        return (self.name, self.store) == (other.name, other.store)


    def __repr__(self) -> str:
        return f"StateArray(name = {self.name!r}, length = {self.length})"


UNSET: Final = object()


class Checked:

    def __init__(self, checker: Callable, default: Any = UNSET,
                 factory: Callable | None = None) -> None:
        if (default is UNSET and factory is None):
            raise ValueError("a checked field needs either a default or a factory")

        self.checker: Callable = checker
        self.default: Any = default
        self.factory: Callable | None = factory
        self.name: str = "?"
        self.owner: str = "?"
        self.slot: str = "?"


    def __set_name__(self, owner: type, name: str) -> None:
        self.name = name
        self.owner = owner.__name__
        self.slot = f"_{name}"


    def __get__(self, obj: Any, owner: type = None) -> Any:
        if (obj is None):
            return UNSET if (self.factory is not None) else self.default
        if (self.slot not in obj.__dict__):
            raise AttributeError(f"{self.owner}.{self.name} has not been initialized")
        return obj.__dict__[self.slot]


    def __set__(self, obj: Any, value: Any) -> None:
        if (value is UNSET and self.factory is not None):
            obj.__dict__[self.slot] = self.factory()
            return

        try:
            obj.__dict__[self.slot] = self.checker(value)
        except ValueError as e:
            raise ValueError(f"{self.owner}.{self.name}: {e}") from e


class CheckedRecord:

    CHECKED_FIELDS: ClassVar[frozenset] = frozenset()


    def __init_subclass__(cls, **kwargs: Any) -> None:
        super().__init_subclass__(**kwargs)
        names: set = set()
        for klass in cls.__mro__:
            names.update(name for name, value in vars(klass).items() if isinstance(value, Checked))
        cls.CHECKED_FIELDS = frozenset(names)


    def __setattr__(self, name: str, value: Any) -> None:
        if (name not in self.CHECKED_FIELDS):
            raise ValueError(f"unknown state member '{name}' being assigned value '{value}'")
        super().__setattr__(name, value)



def format_scalar(name: str, value: Any) -> str:
    NAME_COLUMN: Final = 12
    rendered: str = str(value).lower() if isinstance(value, bool) else f"{value:#06x}"
    return f"{name:<{NAME_COLUMN}}: {rendered}"


def parse_caps_range(key: str) -> (int, int):
    bounds: list = key.split("-")
    if (len(bounds) != 2):
        raise ValueError(f"'{key}' is not a '<low> - <high>' address range")
    return (parse_int(bounds[0]), parse_int(bounds[1]))


def decode_memory(value: str) -> bytes:
    try:
        payload: bytes = base64.b64decode(value, validate = True)
    except binascii.Error as e:
        raise ValueError(f"memory is not valid base64 ({e})") from e

    return payload[:ADDRESS_SPACE].ljust(ADDRESS_SPACE, b"\x00")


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
    privs: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    mpucf: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)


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

    SCALAR_FIELDS: ClassVar[tuple] = (
        "halted", "inSyscall", "syscallPrivs", "inInterrupt",
        "intPending", "intRscratch", "intFlags", "intPrivs", "pc"
    )

    halted: bool      = Checked(StateTypes.boolean, False)
    inSyscall: bool   = Checked(StateTypes.boolean, False)
    syscallPrivs: int = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    inInterrupt: bool = Checked(StateTypes.boolean, False)
    intPending: bool  = Checked(StateTypes.boolean, False)
    intRscratch: int  = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    intFlags: int     = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    intPrivs: int     = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)
    pc: int           = Checked(StateTypes.integer(0x0000, 0xFFFF), 0x0000)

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
        lines: list = [format_scalar(name, getattr(self, name)) for name in self.SCALAR_FIELDS]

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
        section: str = ""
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

                SECTION_KEYS: Final = ("special", "registers", "caps", "mpu", "writes")
                if (key in SECTION_KEYS and len(value) == 0):
                    section = key
                    if (key == "caps"):
                        self.caps[:] = None
                elif (key == "memory"):
                    self.memory[:] = decode_memory(value)
                elif (section == ""):
                    setattr(self, key, value)
                elif (section == "special"):
                    setattr(self.special, key, value)
                elif (section == "registers"):
                    setattr(self.registers, key, value)
                elif (section == "caps"):
                    low, high = parse_caps_range(key)
                    self.caps[low : high + 1] = value
                elif (section == "mpu"):
                    self.mpu[key] = value
                else:
                    self.memory[key] = value
                    writes.append(parse_int(key))
            except ValueError as e:
                raise ValueError(f"line {number}: {e}") from e

        return writes


class AttachmentTrigger(StrEnum):
    STEP = "step"
    WRITE = "write"


@dataclass
class Attachment:
    trigger: AttachmentTrigger
    function: Callable
    ranges: list | None = None


class AttachmentError(Exception):
    pass


def function_name(function: Callable) -> str:
    path: str = getattr(getattr(function, "__code__", None), "co_filename", "")
    name: str = getattr(function, "__name__", repr(function))
    return f"{path}{FUNCTION_SEPARATOR}{name}" if (len(path) > 0) else name


def format_ranges(ranges: list | None) -> str:
    if (ranges is None):
        return "any address"
    return "; ".join(f"{start:#06x}" if (start == stop) else f"{start:#06x} - {stop:#06x}"
                     for start, stop in ranges)


def set_attachment(shell: "Shell", attachment: Attachment) -> None:
    shell.attachments = [
        a for a in shell.attachments
        if (a.trigger != attachment.trigger or a.function is not attachment.function)
    ]
    shell.attachments.append(attachment)


def attachment_fires(attachment: Attachment, writes: list) -> bool:
    if (attachment.trigger == AttachmentTrigger.STEP):
        return True
    if (attachment.ranges is None):
        return len(writes) > 0
    return any(start <= address <= stop
               for address in writes
               for start, stop in attachment.ranges)


def fire_attachments(shell: "Shell", writes: list) -> bool:
    firing: list = [a for a in shell.attachments if attachment_fires(a, writes)]
    if (len(firing) == 0):
        return False

    before: tuple = shell.state.snapshot()
    for attachment in firing:
        try:
            attachment.function(shell.state)
        except Exception as e:
            raise AttachmentError(f"Attachment '{function_name(attachment.function)}' failed "
                                  f"({type(e).__name__}: {e})") from e
    return shell.state.snapshot() != before


MISA_SPEC: Final = "misa-spec-exe"
MISA_NM: Final = "misa-nm"
MISA_OBJDUMP: Final = "misa-objdump"

RECORD_SEPARATOR: Final = "---"


def tool_error(program: str, output: str) -> str:
    message: str = output.strip()
    return f"{program}: {message if (len(message) > 0) else 'the request was rejected'}"


def run_tool(command: list) -> (bool, str):
    try:
        result: CompletedProcess = subprocess.run(command, capture_output = True)
    except OSError as e:
        return (False, f"{command[0]}: {e.strerror}")

    output: str = format_subprocess_output(result)
    if (result.returncode != 0):
        return (False, tool_error(command[0], output))
    return (True, output)


class Spec:

    @staticmethod
    def scratch_file(shell: "Shell", name: str, data: bytes) -> str:
        path: str = os.path.join(shell.workdir.name, name)
        with open(path, "wb") as f:
            f.write(data)
        return path


    @staticmethod
    def memory_path(shell: "Shell") -> str:
        return Spec.scratch_file(shell, "memory.bin", bytes(shell.state.memory.store))


    @staticmethod
    def state_path(shell: "Shell") -> str:
        return Spec.scratch_file(shell, "state.txt", shell.state.serialize().encode("utf-8"))


    @staticmethod
    def memmap_path(shell: "Shell") -> str:
        regions: list = [f"memory {low:#06x} - {high:#06x} : {permissions} ;"
                         for low, high, permissions in shell.state.caps.runs()
                         if permissions is not None]
        return Spec.scratch_file(shell, "memmap.ld", ("\n".join(regions) + "\n").encode("utf-8"))


    @staticmethod
    def initial(shell: "Shell", memmap: str | None) -> (bool, str):
        return run_tool([
            MISA_SPEC, "q0", Spec.memory_path(shell), "0",
            f"{shell.state.special.extns:#06x}", "-",
            Spec.memmap_path(shell) if (memmap is None) else memmap
        ])


    @staticmethod
    def restart(shell: "Shell", memmap: str | None) -> (bool, str):
        ran, output = Spec.initial(shell, memmap)
        if (not ran):
            return (False, output)

        reset: State = State()
        try:
            reset.deserialize(output)
        except ValueError as e:
            return (False, f"{MISA_SPEC} reported a state misa-db cannot read ({e})")

        shell.state = reset
        return (True, "")


    @staticmethod
    def load(shell: "Shell", path: str, offset: int, memmap: str | None) -> (bool, str):
        try:
            with open(path, "rb") as f:
                image: bytes = f.read()
        except OSError as e:
            return (False, f"{path}: {e.strerror}")

        if (not 0 <= offset < ADDRESS_SPACE):
            return (False, f"offset {offset:#x} is outside the address space "
                           f"({0:#x} to {ADDRESS_SPACE - 1:#x})")

        loaded: bytes = image[: ADDRESS_SPACE - offset]
        shell.state.memory[offset : offset + len(loaded)] = loaded
        return Spec.restart(shell, memmap)


    @staticmethod
    def trace(shell: "Shell", limit: int | None) -> Popen:
        return subprocess.Popen(
            [MISA_SPEC, "qi", Spec.state_path(shell), "-" if (limit is None) else f"{limit}", "-",
             "trace"],
            stdout = subprocess.PIPE,
            stderr = subprocess.PIPE,
            text = True,
            bufsize = 1
        )


    @staticmethod
    def records(process: Popen) -> Iterator:
        record: list = []
        reported: bool = False

        for line in process.stdout:
            reported = True
            if (line.strip() == RECORD_SEPARATOR):
                yield "".join(record)
                record = []
            else:
                record.append(line)
        if (reported):
            yield "".join(record)


    @staticmethod
    def close(process: Popen) -> str:
        if (process.poll() is None):
            process.kill()

        errors: str = process.stderr.read()
        process.stdout.close()
        process.stderr.close()
        process.wait()
        return errors


    @staticmethod
    def resume(shell: "Shell", limit: int | None) -> None:
        if (shell.state.halted):
            shell.stdout.write("Simulator is halted.\n")
            return

        remaining: int | None = limit
        steps: int = 0
        hit: int | None = None
        stopped: str = ""

        while True:
            try:
                process: Popen = Spec.trace(shell, remaining)
            except OSError as e:
                shell.stdout.write(f"{MISA_SPEC}: {e.strerror}\n")
                return

            records: Iterator = Spec.records(process)
            first: str | None = None
            mutated: bool = False

            try:
                first = next(records, None)
                if (first is not None):
                    shell.state.deserialize(first)
                    for record in records:
                        writes: list = shell.state.deserialize(record)
                        steps += 1
                        if (remaining is not None):
                            remaining -= 1

                        mutated = fire_attachments(shell, writes)
                        if (shell.state.pc in shell.breakpoints):
                            hit = shell.state.pc
                            break
                        if (mutated):
                            break
            except KeyboardInterrupt:
                stopped = f"Interrupted after {steps} steps."
            except AttachmentError as e:
                stopped = f"{e} after {steps} steps."
            except ValueError as e:
                stopped = f"{MISA_SPEC} reported a record misa-db cannot read ({e})."

            errors: str = Spec.close(process)
            if (first is None):
                shell.stdout.write(f"{tool_error(MISA_SPEC, errors)}\n")
                return

            if (not (mutated and hit is None and len(stopped) == 0
                     and not shell.state.halted and remaining != 0)):
                break

        if (len(stopped) > 0):
            shell.stdout.write(f"{stopped}\n")
        elif (hit is not None):
            shell.stdout.write(f"Breakpoint hit at {hit:#06x} after {steps} steps.\n")
        elif (shell.state.halted):
            shell.stdout.write(f"Simulator halted after {steps} steps "
                               f"(cause {shell.state.special.cause:#06x}).\n")
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")


HISTORY_FILE: Final = os.path.expanduser("~/.misa_history")


@dataclass
class Command:
    name: str
    callback: Callable
    usage: str
    short_desc: str
    long_desc: str = field(default_factory = str)
    aliases: list = field(default_factory = list)
    arg_types: list = field(default_factory = list)
    last_optional: bool = field(default = False)
    last_default: Any = field(default = None)
    subcommands: list = field(default_factory = list)


def parse_args(shell: "Shell",
               arg_str: str,
               types: list,
               last_optional: bool = False,
               last_default: Any = None) -> (bool, list | str):
    num_args: str = f"{len(types)}" if not last_optional else f"{len(types) - 1} or {len(types)}"
    if (arg_str is None):
        return (False, f"No arguments provided, expected {num_args}")

    args: list = arg_str.split()
    values: list = []
    if (len(args) > len(types)):
        return (False, f"Incorrect number of arguments, expected {num_args}, found {len(args)}")

    for i, arg in enumerate(args):
        try:
            values.append(types[i](shell, arg))
        except ValueError as e:
            return (False, f"Incorrect type for argument '{arg}' ({e})")
    if (len(args) < len(types) and last_optional):
        values.append(last_default)

    if (len(values) != len(types)):
        return (False, f"Incorrect number of arguments, expected {num_args}, found {len(args)}")
    return (True, values)


def resolve_command(commands: list, tokens: list) -> Command | None:
    if (len(tokens) == 0):
        return None

    command: Command | None = next(
        (c for c in commands if tokens[0] == c.name or tokens[0] in c.aliases),
        None
    )
    if (command is None or len(tokens) == 1):
        return command
    return resolve_command(command.subcommands, tokens[1:])


def complete_path(commands: list, tokens: list, text: str) -> list:
    level: list = commands
    if (len(tokens) > 0):
        command: Command | None = resolve_command(commands, tokens)
        if (command is None):
            return []
        level = command.subcommands
    return [c.name for c in level if c.name.startswith(text)]


def dispatch_command(shell: "Shell", command: Command, arg_str: str) -> Any:
    if (len(command.subcommands) > 0):
        tokens: list = arg_str.split(maxsplit = 1)
        sub: Command | None = resolve_command(command.subcommands, tokens[:1])
        if (sub is None):
            if (len(tokens) == 0):
                shell.stdout.write(f"`{command.name}' requires a subcommand\n")
            else:
                shell.stdout.write(f"Undefined {command.name} subcommand `{tokens[0]}'\n")
            shell.stdout.write(f"Usage: {command.usage}\n")
            return None
        return dispatch_command(shell, sub, tokens[1] if len(tokens) > 1 else "")

    parsed, args = parse_args(
        shell,
        arg_str,
        command.arg_types,
        last_optional = command.last_optional,
        last_default = command.last_default
    )
    if (not parsed):
        shell.stdout.write(f"{args}\n")
        shell.stdout.write(f"Usage: {command.usage}\n")
        return None
    return command.callback(shell, args)


def print_command_help(shell: "Shell", command: Command) -> None:
    formatter: SmartHelpFormatter = SmartHelpFormatter("")
    formatted_long_desc: str = formatter._fill_text(command.long_desc,
                                                    formatter._width,
                                                    " " * formatter._current_indent)
    shell.stdout.write(f"\033[1m{', '.join([command.name] + command.aliases)}\033[0m\n")
    shell.stdout.write(f"{command.short_desc}\n")
    shell.stdout.write(f"Usage: {command.usage}\n")
    if (len(formatted_long_desc) > 0):
        shell.stdout.write(f"{formatted_long_desc}\n")

    if (len(command.subcommands) > 0):
        shell.stdout.write("\nSubcommands:\n")
        for sub in command.subcommands:
            names: str = ", ".join([sub.name] + sub.aliases)
            shell.stdout.write(f"  \033[1m{names}\033[0m -- {sub.short_desc}\n")


def check_command_names(commands: list, prefix: str = "") -> None:
    seen: set = set()
    for command in commands:
        for name in [command.name] + command.aliases:
            if (name in seen):
                raise ValueError(f"Duplicate command name `{prefix}{name}'")
            seen.add(name)
        check_command_names(command.subcommands, prefix = f"{prefix}{command.name} ")


def register_commands(cls: type, commands: list) -> None:
    check_command_names(commands)

    for command in commands:
        def make_do(c: Command) -> Callable:
            def do_fn(self, arg_str: str) -> Any:
                return dispatch_command(self, c, arg_str)
            do_fn.__doc__ = f"{c.usage} -- {c.short_desc}"
            do_fn.__name__ = f"do_{c.name}"
            return do_fn

        def make_complete(c: Command) -> Callable:
            def complete_fn(self, text: str, line: str, begidx: int, _endidx: int) -> list:
                return complete_path(c.subcommands, line[:begidx].split()[1:], text)
            complete_fn.__name__ = f"complete_{c.name}"
            return complete_fn

        do_method: Callable = make_do(command)
        complete_method: Callable = make_complete(command)
        for name in [command.name] + command.aliases:
            setattr(cls, f"do_{name}", do_method)
            setattr(cls, f"complete_{name}", complete_method)


class CommandCallbacks:

    @staticmethod
    def callback_load(shell: "Shell", args: list) -> None:
        loaded, output = Spec.load(shell, args[0], args[1], memmap = None)
        if (not loaded):
            shell.stdout.write(f"{output}\n")
            return
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")


    @staticmethod
    def callback_symbol_file(shell: "Shell", args: list) -> None:
        named, output = run_tool([MISA_NM, args[0]])
        if (not named):
            shell.stdout.write(f"{output}\n")
            return

        new_symbols: dict = {
            sym: int(addr, 16)
            for addr, sym in re.findall(r"<- ([0-9a-fA-F]{4}) ([a-zA-Z0-9_]+)", output)
        }
        shell.symbols.update(new_symbols)
        shell.last_sym_file = args[0]
        shell.stdout.write(f"Imported {len(new_symbols)} new symbols\n")


    @staticmethod
    def callback_disassemble(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            start, stop = max(0x0000, shell.state.pc - 8), min(0xFFFF, shell.state.pc + 16)
        else:
            start, stop = args[0]

        sym_file_options: list = \
            ["-g", f"{shell.last_sym_file}"] if shell.last_sym_file is not None else []
        disassembled, output = run_tool(
            [
                MISA_OBJDUMP, "-D", Spec.memory_path(shell),
                "--start-address", f"{start}",
                "--stop-address", f"{stop}",
                *sym_file_options
            ])
        if (not disassembled):
            shell.stdout.write(f"{output}\n")
            return

        pc_str: str = "0x{:04X}".format(shell.state.pc)
        lines_with_pc: list = [
            ("->" if line.startswith(pc_str) else "  ") + "  " + line
            for line in output.splitlines()
        ]
        shell.stdout.write("\n".join(lines_with_pc) + "\n")


    @staticmethod
    def callback_reset(shell: "Shell", _: list) -> None:
        reset, output = Spec.restart(shell, memmap = None)
        if (not reset):
            shell.stdout.write(f"{output}\n")
            return
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")


    @staticmethod
    def callback_step(shell: "Shell", args: list) -> None:
        Spec.resume(shell, args[0])


    @staticmethod
    def callback_continue(shell: "Shell", _: list) -> None:
        Spec.resume(shell, None)


    @staticmethod
    def callback_interrupt(shell: "Shell", _: list) -> None:
        shell.state.intPending = True
        shell.stdout.write("Interrupt is pending.\n")


    @staticmethod
    def callback_breakpoint(shell: "Shell", args: list) -> None:
        shell.breakpoints.add(args[0])
        shell.stdout.write(f"Breakpoint set at {args[0]:#06x}.\n")


    @staticmethod
    def callback_delete_breakpoint(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            shell.breakpoints.clear()
            shell.stdout.write("All breakpoints cleared.\n")
        else:
            removed: True = args[0] in shell.breakpoints
            shell.breakpoints.discard(args[0])
            shell.stdout.write(
                f"Breakpoint at {args[0]:#06x} removed.\n" if removed else
                f"No breakpoint set at {args[0]:#06x}.\n"
            )


    @staticmethod
    def callback_delete_attachment(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            shell.attachments.clear()
            shell.stdout.write("All attachments removed.\n")
            return

        name: str = function_name(args[0])
        kept: list = [a for a in shell.attachments if a.function is not args[0]]
        removed: int = len(shell.attachments) - len(kept)
        shell.attachments = kept
        shell.stdout.write(
            f"Removed {removed} attachment{'' if (removed == 1) else 's'} for {name}.\n"
            if (removed > 0) else f"Nothing is attached for {name}.\n"
        )


    @staticmethod
    def callback_info_attachments(shell: "Shell", _: list) -> None:
        if (len(shell.attachments) == 0):
            shell.stdout.write("No attachments set.\n")
            return

        for attachment in shell.attachments:
            shell.stdout.write(f"  {attachment.trigger:<6} "
                               f"{function_name(attachment.function)}")
            if (attachment.trigger == AttachmentTrigger.WRITE):
                shell.stdout.write(f" ({format_ranges(attachment.ranges)})")
            shell.stdout.write("\n")


    @staticmethod
    def callback_info_registers(shell: "Shell", _: list) -> None:
        PER_LINE: Final = 2

        for index, reg in enumerate(fields(shell.state.registers)):
            val: int = getattr(shell.state.registers, reg.name)
            shell.stdout.write(f"  {reg.name.upper():<12} {val:#04x}  ({val:3d})")
            if ((index + 1) % PER_LINE == 0):
                shell.stdout.write("\n")

        shell.stdout.write("\n")

        for csr in fields(shell.state.special):
            val = getattr(shell.state.special, csr.name)
            shell.stdout.write(f"  {csr.name.upper():<8} {val:#06x}  ({val:5d})\n")

        shell.stdout.write(f"  {'PC':<8} {shell.state.pc:#06x}  ({shell.state.pc:5d})\n")


    @staticmethod
    def callback_info_breakpoints(shell: "Shell", _: list) -> None:
        if (len(shell.breakpoints) == 0):
            shell.stdout.write("No breakpoints set.\n")
            return

        for addr in sorted(shell.breakpoints):
            shell.stdout.write(f"  {addr:#06x}")
            sym: str = next((k for k, v in shell.symbols.items() if v == addr), None)
            if (sym is not None):
                shell.stdout.write(f" ({sym})")
            shell.stdout.write("\n")


    @staticmethod
    def callback_examine(shell: "Shell", args: list) -> None:
        PER_LINE: Final = 8
        address, count = args[0], args[1]

        if (not 0 <= address < ADDRESS_SPACE):
            shell.stdout.write(f"{address:#x} is outside the address space "
                               f"({0:#x} to {ADDRESS_SPACE - 1:#x})\n")
            return

        for start in range(address, min(address + count, ADDRESS_SPACE), PER_LINE):
            chunk: list = shell.state.memory[start : min(start + PER_LINE,
                                                         address + count,
                                                         ADDRESS_SPACE)]
            hex_part: str = " ".join(f"{b:02x}" for b in chunk)
            shell.stdout.write(f"  {start:#06x}:  {hex_part}\n")


    @staticmethod
    def callback_set(shell: "Shell", args: list) -> None:
        pass  # TODO


    @staticmethod
    def callback_attach_step(shell: "Shell", args: list) -> None:
        set_attachment(shell, Attachment(AttachmentTrigger.STEP, args[0]))
        shell.stdout.write(f"Attached {function_name(args[0])} after every step.\n")


    @staticmethod
    def callback_attach_write(shell: "Shell", args: list) -> None:
        set_attachment(shell, Attachment(AttachmentTrigger.WRITE, args[0], args[1]))
        shell.stdout.write(f"Attached {function_name(args[0])} after writes to "
                           f"{format_ranges(args[1])}.\n")


    @staticmethod
    def callback_run_script(shell: "Shell", args: list) -> None:
        pass  # TODO


    @staticmethod
    def callback_run_commands(shell: "Shell", args: list) -> None:
        pass  # TODO


    @staticmethod
    def callback_quit(shell: "Shell", _: list) -> None:
        readline.write_history_file(HISTORY_FILE)
        shell.stdout.write("Goodbye.\n")
        return True


FUNCTION_SEPARATOR: Final = "::"


def load_module(shell: "Shell", path: str) -> ModuleType:
    full_path: str = os.path.abspath(path)
    if (full_path in shell.modules):
        return shell.modules[full_path]

    name: str = os.path.splitext(os.path.basename(full_path))[0]
    spec: ModuleSpec | None = importlib.util.spec_from_file_location(name, full_path)
    if (spec is None or spec.loader is None):
        raise ValueError(f"'{path}' is not a Python module")

    module: ModuleType = importlib.util.module_from_spec(spec)
    try:
        spec.loader.exec_module(module)
    except OSError as e:
        raise ValueError(f"'{path}' could not be read ({e.strerror})") from e
    except Exception as e:
        raise ValueError(f"'{path}' failed to load ({type(e).__name__}: {e})") from e

    shell.modules[full_path] = module
    return module


class CommandTypes:

    @staticmethod
    def integer(_: "Shell", string: str) -> int:
        return int(string, 0)


    @staticmethod
    def count(shell: "Shell", string: str) -> int:
        value: int = CommandTypes.integer(shell, string)
        if (value < 0):
            raise ValueError(f"'{string}' is not a count")
        return value


    @staticmethod
    def string(_: "Shell", string: str) -> str:
        return string


    @staticmethod
    def symbol(shell: "Shell", string: str) -> int:
        try:
            return CommandTypes.integer(shell, string)
        except ValueError:
            pass

        if (string not in shell.symbols):
            raise ValueError(f"Symbol '{string}' is not defined")
        return shell.symbols[string]


    @staticmethod
    def address_range(shell: "Shell", string: str) -> (int, int):
        parts: list = string.split(",")
        if (len(parts) not in {1, 2}):
            raise ValueError(
                f"Address range '{string}' is not <start>[,<stop>] or <start>[,<+count>]"
            )

        start: int = CommandTypes.symbol(shell, parts[0])
        if (len(parts) == 1):
            stop: int = start + 16
        else:
            if (parts[1].startswith("+")):
                count: int = CommandTypes.integer(shell, parts[1][1:])
                stop: int = start + count
            else:
                stop: int = CommandTypes.symbol(shell, parts[1])

        return (start, stop)


    @staticmethod
    def watch_range(shell: "Shell", string: str) -> (int, int):
        parts: list = string.split(",")
        if (len(parts) not in {1, 2} or any(len(p) == 0 for p in parts)):
            raise ValueError(
                f"Watch range '{string}' is not <start>[,<stop>] or <start>[,<+count>]"
            )

        start: int = CommandTypes.symbol(shell, parts[0])
        if (len(parts) == 1):
            stop: int = start
        elif (parts[1].startswith("+")):
            count: int = CommandTypes.count(shell, parts[1][1:])
            if (count == 0):
                raise ValueError(f"Watch range '{string}' covers no addresses")
            stop: int = start + count - 1
        else:
            stop: int = CommandTypes.symbol(shell, parts[1])

        if (stop < start):
            raise ValueError(f"Watch range '{string}' ends before it starts")
        if (not 0 <= start <= stop < ADDRESS_SPACE):
            raise ValueError(f"Watch range '{string}' is outside the address space "
                             f"({0:#x} to {ADDRESS_SPACE - 1:#x})")
        return (start, stop)


    @staticmethod
    def watch_set(shell: "Shell", string: str) -> list:
        return [CommandTypes.watch_range(shell, r) for r in string.split(";")]


    @staticmethod
    def function(shell: "Shell", string: str) -> Callable:
        path, separator, name = string.partition(FUNCTION_SEPARATOR)
        if (len(separator) == 0 or len(path) == 0 or len(name) == 0):
            raise ValueError(f"Function '{string}' is not "
                             f"<file>{FUNCTION_SEPARATOR}<function>")

        function: Any = getattr(load_module(shell, path), name, None)
        if (function is None):
            raise ValueError(f"Function '{name}' is not defined in '{path}'")
        if (not callable(function)):
            raise ValueError(f"'{name}' in '{path}' is not a function")
        return function


COMMANDS: Final = [
    Command(
        name          = "load",
        callback      = CommandCallbacks.callback_load,
        usage         = "load <file> [offset]",
        short_desc    = "Load a binary image into memory and reset the simulator.",
        long_desc     = ("Given any file path, `load' will read the contents of the file and begin "
                         "loading bytes from the start of the file into the simulator memory at "
                         "the address given by [offset]. Loading ends when either the entire file "
                         "has been loaded, or the end of memory is reached. Bytes in the simulator "
                         "memory that are not touched by `load' have an undefined initial state."
                         "\n\n"
                         "After loading is completed, the simulator is reset in an equivalent "
                         "manner to executing the `reset' command. If the file fails to open, "
                         "the simulator state will not be affected."),
        arg_types     = [CommandTypes.string, CommandTypes.integer],
        last_optional = True,
        last_default  = 0x0000
    ),
    Command(
        name       = "symbol-file",
        aliases    = ["symbol", "sym"],
        callback   = CommandCallbacks.callback_symbol_file,
        usage      = "symbol-file <file>",
        short_desc = "Load the symbol table from an object file.",
        long_desc  = ("Given a path to a MISA_LF object file, `symbol-file` will read the symbol "
                      "table from that object file and save the mapping of symbol names and "
                      "addresses for use by `breakpoint' and other commands."
                      "\n\n"
                      "If multiple loaded files contain the same symbol definition, only the "
                      "address of the last file loaded will be preserved. However, breakpoints "
                      "or other persistent references to the old symbol address will not be "
                      "retroactively changed by a new load."
                      "\n\n"
                      "Since object files use symbol addresses relative to the code segment in "
                      "a single translation unit, the recommended usage of `symbol-file' is with "
                      "the debug object file generated by `misa-ld -g <file>'. The flat binary "
                      "generated by the linker can be loaded with `load', the debug symbol file "
                      "can be loaded to easily reference symbols within the loaded binary."),
        arg_types  = [CommandTypes.string]
    ),
    Command(
        name          = "disassemble",
        aliases       = ["disass"],
        callback      = CommandCallbacks.callback_disassemble,
        usage         = "disassemble [start,[stop|+count]]",
        short_desc    = "Disassemble a specific section of memory",
        long_desc     = ("Default is within +16/-8 bytes of the program counter value. The single "
                         "optional argument specifies a <start> byte address to begin disassembly "
                         "along with an optional <stop> address or offset <+count> from <start>. "
                         "If no stop/count is specified, a count of +16 will be used."
                         "\n\n"
                         "Disassembly runs over the memory the simulator holds at the moment the "
                         "command is given rather than over the file that memory was loaded from, "
                         "so it reflects every write the program has made to instruction memory."
                         "\n\n"
                         "If a symbol file has previously been loaded with `symbol-file', and that "
                         "file still exists on disk, it will be used in the disassembly process to "
                         "fill in immediates and insert labels. Only the more recently-loaded "
                         "file will be used for this purpose."
                         "\n\n"
                         "Additionally, if a symbol file has been loaded, symbol names can be "
                         "used for the <start> and <stop> parameters. Symbol to address "
                         "translation will be performed using the most recently-loaded symbol "
                         "definitions."),
        arg_types     = [CommandTypes.address_range],
        last_optional = True
    ),
    Command(
        name       = "reset",
        callback   = CommandCallbacks.callback_reset,
        usage      = "reset",
        short_desc = "Jump to the reset vector.",
        long_desc  = ("Resetting the processor performs all steps required by the MISA instruction "
                      "set architecture. Upon reset, the program counter will be set to the "
                      "address of the reset vector. The processor will immediately be ready for "
                      "instruction execution via `step' or `continue'.")
    ),
    Command(
        name          = "step",
        aliases       = ["si", "s"],
        callback      = CommandCallbacks.callback_step,
        usage         = "step [n]",
        short_desc    = "Single-step by a certain number of instructions.",
        long_desc     = ("If the processor is not halted, at most [n] instructions will be "
                         "simulated. Stepping of many instructions will end early if the "
                         "processor halts for any reason. Faults and system calls will not stop "
                         "the instruction stepping. By default, [n] is 1."),
        arg_types     = [CommandTypes.count],
        last_optional = True,
        last_default  = 1
    ),
    Command(
        name       = "continue",
        aliases    = ["cont", "c"],
        callback   = CommandCallbacks.callback_continue,
        usage      = "continue",
        short_desc = "Run until a breakpoint or halt."
    ),
    Command(
        name       = "interrupt",
        aliases    = ["int"],
        callback   = CommandCallbacks.callback_interrupt,
        usage      = "interrupt",
        short_desc = "Assert the processor's interrupt pin.",
        long_desc  = ("The interrupt pin is asserted such that an interrupt will be taken (if "
                      "possible in the current processor state) on the next step. This command is "
                      "equivalent to `set intPending true'")
    ),
    Command(
        name       = "breakpoint",
        aliases    = ["break", "br", "b"],
        callback   = CommandCallbacks.callback_breakpoint,
        usage      = "breakpoint <addr|sym>",
        short_desc = "Set a breakpoint at an address or imported symbol.",
        long_desc  = ("Breakpoints may be set either by specifying an absolute address in memory "
                      "or by specifying the name of a symbol imported via `symbol-file'. Symbol "
                      "breakpoints will be translated to addresses immediately and thus be "
                      "unaffected by subsequent `symbol-file' commands."
                      "\n\n"
                      "When the program counter is incremented to an address with a breakpoint, "
                      "the `step' and `continue' commands will stop advancing the simulation and "
                      "report the hit breakpoint. Breakpoints must be placed at the lower byte "
                      "of instructions to hit correctly."),
        arg_types  = [CommandTypes.symbol]
    ),
    Command(
        name          = "delete",
        aliases       = ["del", "d"],
        callback      = None,
        usage         = "delete <breakpoint|attachment>",
        short_desc    = "Remove a breakpoint or attached function.",
        long_desc     = ("Breakpoints may be deleted either by specifying an absolute address in "
                         "memory of an existing breakpoint or by specifying the name of a symbol "
                         "imported via `symbol-file'. Specifying a symbol will cause a lookup "
                         "of that symbol's address (if imported) and then an attempt to delete "
                         "a breakpoint with that address."
                         "\n\n"
                         "Attached functions must be deleted by providing the path, module, and "
                         "function name used in the `attach' command."
                         "\n\n"
                         "All breakpoints and attached functions can be deleted by omitting the "
                         "optional argument. If a specified breakpoint or attached function does "
                         "not exist, nothing will be deleted."),
        subcommands   = [
            Command(
                name          = "breakpoint",
                aliases       = ["break", "b"],
                callback      = CommandCallbacks.callback_delete_breakpoint,
                usage         = "delete breakpoint [addr|sym]",
                short_desc    = "Remove a specific breakpoint or all breakpoints.",
                arg_types     = [CommandTypes.symbol],
                last_optional = True
            ),
            Command(
                name          = "attachment",
                aliases       = ["attach", "a"],
                callback      = CommandCallbacks.callback_delete_attachment,
                usage         = "delete attachment [func]",
                short_desc    = "Remove attachments with a specific function or all functions.",
                arg_types     = [CommandTypes.function],
                last_optional = True
            )
        ]
    ),
    Command(
        name       = "info",
        aliases    = ["i"],
        callback   = None,
        usage      = "info <attachments|breakpoints|registers>",
        short_desc = "Display simulator state.",
        subcommands = [
            Command(
                name       = "attachments",
                aliases    = ["attach", "a"],
                callback   = CommandCallbacks.callback_info_attachments,
                usage      = "info attachments",
                short_desc = "Display the list of all attached functions."
            ),
            Command(
                name       = "breakpoints",
                aliases    = ["break", "b"],
                callback   = CommandCallbacks.callback_info_breakpoints,
                usage      = "info breakpoints",
                short_desc = "Display the list of all active breakpoints."
            ),
            Command(
                name       = "registers",
                aliases    = ["reg", "r"],
                callback   = CommandCallbacks.callback_info_registers,
                usage      = "info registers",
                short_desc = "Display the contents of all general purpose and special registers."
            )
        ]
    ),
    Command(
        name          = "examine",
        aliases       = ["exam", "x"],
        callback      = CommandCallbacks.callback_examine,
        usage         = "examine <addr|sym> [count]",
        short_desc    = "Dump memory as hex bytes.",
        arg_types     = [CommandTypes.symbol, CommandTypes.count],
        last_optional = True,
        last_default  = 16
    ),
    Command(
        name       = "set",
        callback   = CommandCallbacks.callback_set,
        usage      = "set <name> <value>",
        short_desc = "Set part of the processor's state to a specific value.",
        long_desc  = ("State <name> parameters are those used by the misa-spec state file grammar. "
                      "Nested fields may be accessed with dot notation (e.g. `registers.rx'), and "
                      "array-like fields may be accessed with Python-style array/slice notation "
                      "(e.g. `memory[0x0000 : 0x0002] = [0xA5, 0xA5]')."
                      "\n\n"
                      "Values are checked for the correct type and basic ranges (e.g. 0x00-0xFF "
                      "for registers). Functional dependencies are not checked, and the user must "
                      "be careful not to create a semantically invalid state."),
        arg_types = [CommandTypes.string, CommandTypes.string]
    ),
    Command(
        name       = "attach",
        callback   = None,
        usage      = "attach <step|write>",
        short_desc = "Attach a callback function to execute after a particular trigger condition.",
        long_desc  = ("Callback functions are Python functions provided as /path/to/file.py::func. "
                      "Relative paths are permitted (file.py::func), and are relative to the "
                      "current working directory. Callbacks will be invoked after a simulation "
                      "step which caused the specific trigger, and are expected to have the "
                      "signature `(misa-db.State,) -> None'. The processor State object is passed "
                      "by reference, and may be modified by the callback function."),
        subcommands = [
            Command(
                name       = "step",
                callback   = CommandCallbacks.callback_attach_step,
                usage      = "attach step <func>",
                short_desc = "Attach a callback function execute after every simulator step",
                arg_types  = [CommandTypes.function]
            ),
            Command(
                name       = "write",
                callback   = CommandCallbacks.callback_attach_write,
                usage      = "attach write <func> [start,[stop|+count];...]",
                short_desc = "Attach a callback function execute after writes.",
                long_desc  = ("By default, the callback will run after every write performed with "
                              "the `ST' instruction. Optionally, the trigger can be limited to "
                              "writes to specific addresses. <start> specifies a byte address "
                              "to begin checking, and <stop> specifies an end address (inclusive) "
                              "or <+count> specifies a number of bytes from <start> to check. "
                              "A <start> given on its own checks exactly that one address. "
                              "Multiple ranges can be specified this way, separated by semicolons."
                              "\n\n"
                              "If a symbol file has been loaded and still exists on disk, symbol "
                              "names can also be used as the <start> and <stop> parameters. Symbol "
                              "to address translation will be performed using the most "
                              "recently-loaded symbol definitions."),
                arg_types  = [CommandTypes.function, CommandTypes.watch_set],
                last_optional = True,
                last_default  = None
            )
        ]
    ),
    Command(
        name       = "run",
        callback   = None,
        usage      = "run <script|commands>",
        short_desc = "Run a Python script or command sequence.",
        long_desc  = ("Script functions are Python functions provided as /path/to/file.py::func. "
                      "See `help attach' for more information on such functions."
                      "\n\n"
                      "Command files are text files with contain a sequence of newline-separated "
                      "commands to execute in order. `run commands <file>' is equivalent to typing "
                      "out each command in <file> into this command prompt."),
        subcommands = [
            Command(
                name       = "script",
                callback   = CommandCallbacks.callback_run_script,
                usage      = "run script <func>",
                short_desc = "Run a Python function.",
                arg_types  = [CommandTypes.function]
            ),
            Command(
                name       = "commands",
                callback   = CommandCallbacks.callback_run_commands,
                usage      = "run commands <file>",
                short_desc = "Run a sequence of CLI commands from a file.",
                arg_types  = [CommandTypes.string]
            )
        ]
    ),
    Command(
        name       = "quit",
        aliases    = ["q"],
        callback   = CommandCallbacks.callback_quit,
        usage      = "quit",
        short_desc = "Exit the simulator"
    )
]


class Shell(cmd.Cmd):

    intro: str = "misa-spec interactive debugger. Type 'help' for commands, 'quit' to exit."
    prompt: str = "(misa-db) "
    identchars: str = cmd.IDENTCHARS + "-"


    do_EOF = CommandCallbacks.callback_quit


    def do_help(self, arg_str: str) -> None:
        """help [command [subcommand...]] -- Describe a command or list all commands."""
        tokens: list = arg_str.split()
        if (len(tokens) == 0):
            super().do_help("")
            return

        command: Command | None = resolve_command(COMMANDS, tokens)
        if (command is None):
            self.stdout.write(f"Undefined command `{' '.join(tokens)}'\n")
            return
        print_command_help(self, command)


    def complete_help(self, text: str, line: str, begidx: int, _endidx: int) -> list:
        return complete_path(COMMANDS, line[:begidx].split()[1:], text)


    def print_topics(self, header, cmds, _unused1, _unused2):
        if (not cmds or "undocumented" in header.lower()):
            return

        self.stdout.write(f"{header}\n")
        self.stdout.write("=" * len(header) + "\n")
        for command in COMMANDS:
            self.stdout.write(f"  \033[1m{command.name}\033[0m -- {command.short_desc}\n")
        self.stdout.write("\n")


    def cmdloop(self, intro: str = None):
        self.stdout.write(f"{self.intro}\n")
        while True:
            try:
                super().cmdloop(intro = "")
                break
            except KeyboardInterrupt:
                self.stdout.write("^C\n")


    def __init__(self, binary_file: str | None = None, memmap_file: str | None = None,
                 extns: int = 0x0000) -> None:
        super().__init__()
        self.workdir: TemporaryDirectory = TemporaryDirectory(prefix = "misa-db-")

        self.state: State = State()
        self.state.special.extns = extns

        self.symbols: dict = {}
        self.breakpoints: set = set()
        self.last_sym_file: str | None = None
        self.modules: dict = {}
        self.attachments: list = []

        if (binary_file is None):
            started, output = Spec.restart(self, memmap_file)
        else:
            started, output = Spec.load(self, binary_file, 0x0000, memmap_file)
        if (not started):
            self.stdout.write(f"{output}\n")

        try:
            readline.read_history_file(HISTORY_FILE)
        except FileNotFoundError:
            pass
        readline.set_history_length(1000)


def main() -> None:
    parser: ArgumentParser = ArgumentParser(
        formatter_class = SmartHelpFormatter,
        description = "misa-spec interactive debugger"
    )
    parser.add_argument("-e", "--extension", nargs = "*", metavar = "<extension>", default = [],
                        choices = {"dynamichw", "syscall", "privilege", "interrupt"},
                        help = "enable architecture extension <extension> in the simulator")
    parser.add_argument("-M", "--memmap", metavar = "<memmap>",
                        help = "provide the memory described by the memory map file <memmap>")
    parser.add_argument("binary", nargs = "?", help = "Binary image to load at startup")
    args: Namespace = parser.parse_args()

    shell: Shell = Shell(args.binary, args.memmap, get_extn_bits(args.extension))
    shell.cmdloop()


if (__name__ == "__main__"):
    register_commands(Shell, COMMANDS)
    main()
