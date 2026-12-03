#!/usr/bin/python3


# TODO: Other commands to add
#
# interrupt, int: Assert the interrupt pin
#
# attach <step|write> <file.py::function> [addr]: Call a python function every time the simulator
#   is stepped, or every time a write happens (optionally to a specific memory address). The delete
#   command can be used to remove attachments too. Attached functions must have the following
#   signature:
#
#     (State,) -> None
#
#   The state is passed by reference and may be edited by the attached function. If the attached
#   function creates a semantically invalid state, the following running behavior is undefined.
#   Attached functions are called in the order they were attached, after the simulator step occurs.
#
# run <script|commands> <file.py::function|file>:
#   run script  :  Call a python function with the signature (State,) -> None. The state
#   is passed by reference and can be modified. This command enables basic scripting (e.g. for a
#   custom state reset routine, for writing large blocks of memory, etc)
#   run commands  :  Read the text file <file> which contains newline-separated misa-db CLI commands
#   and run them in the order provided, as if they were typed one after another into the CLI. This
#   command makes it easy to bundle common sequences of CLI commands (e.g. attach a bunch of monitor
#   functions, set up breakpoints, reset the debugger/simulator, and continue to a main function).
#
# set <name> <value>: Sets part of the state to the specified value. The <name> parameter is one
#   of the fields in the misa-spec state file grammar. Nested values use dot notation (e.g.
#   `special.flags` or `registers.ru`). Memory, the MPU, and caps can be accessed with Python array
#   notation (e.g. `memory[0xFFF0]` or `memory[0x0000 : 0x0200]` or `mpu[0]`). Caps are indexed by
#   address rather than by region, so a whole region is painted with a slice (e.g.
#   `caps[0x0000 : 0x0200] = rwx`); the region lines of the state file grammar are recovered by
#   run-length encoding at serialization time. Under the hood, the set expands to something like a
#   type check followed by `eval(f"state.{name} = {value}")`, which enables the supported syntax for
#   accessing state members.


from argparse import ArgumentParser, Namespace
import base64
import binascii
import cmd
from dataclasses import dataclass, field, fields
import os
import re
import readline
import subprocess
from subprocess import CompletedProcess, Popen
from tempfile import TemporaryDirectory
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
        SCALAR_FIELDS: Final = (
            "halted", "inSyscall", "syscallPrivs", "inInterrupt",
            "intPending", "intRscratch", "intFlags", "intPrivs", "pc"
        )
        lines: list = [format_scalar(name, getattr(self, name)) for name in SCALAR_FIELDS]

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


    def deserialize(self, string: str) -> None:
        section: str = ""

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
            except ValueError as e:
                raise ValueError(f"line {number}: {e}") from e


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

        try:
            process: Popen = Spec.trace(shell, limit)
        except OSError as e:
            shell.stdout.write(f"{MISA_SPEC}: {e.strerror}\n")
            return

        records: Iterator = Spec.records(process)
        first: str | None = None
        steps: int = 0
        hit: int | None = None
        stopped: str = ""

        try:
            first = next(records, None)
            if (first is not None):
                shell.state.deserialize(first)
                for record in records:
                    shell.state.deserialize(record)
                    steps += 1
                    if (shell.state.pc in shell.breakpoints):
                        hit = shell.state.pc
                        break
        except KeyboardInterrupt:
            stopped = f"Interrupted after {steps} steps."
        except ValueError as e:
            stopped = f"{MISA_SPEC} reported a record misa-db cannot read ({e})."

        errors: str = Spec.close(process)
        if (first is None):
            shell.stdout.write(f"{tool_error(MISA_SPEC, errors)}\n")
            return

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
    last_optional: bool = False
    last_default: Any = None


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


def register_commands(cls: type, commands: list) -> None:
    for spec in commands:
        def make_do(s: Command) -> Callable:
            def do_fn(self, arg_str: str):
                parsed, args = parse_args(
                    self,
                    arg_str,
                    s.arg_types,
                    last_optional = s.last_optional,
                    last_default = s.last_default
                )
                if (not parsed):
                    self.stdout.write(f"{s.usage}\n")
                    self.stdout.write(f"{args}\n")
                    return None
                return s.callback(self, args)
            do_fn.__doc__ = f"{s.usage} -- {s.short_desc}"
            do_fn.__name__ = f"do_{s.name}"
            return do_fn

        do_method: Callable = make_do(spec)
        setattr(cls, f"do_{spec.name}", do_method)
        for alias in spec.aliases:
            setattr(cls, f"do_{alias}", do_method)

        def make_help(s: Command) -> Callable:
            def help_fn(self):
                formatter: SmartHelpFormatter = SmartHelpFormatter("")
                formatted_long_desc: str = formatter._fill_text(s.long_desc,
                                                                formatter._width,
                                                                " " * formatter._current_indent)
                self.stdout.write(f"\033[1m{', '.join([s.name] + s.aliases)}\033[0m\n")
                self.stdout.write(f"{s.short_desc}\n")
                self.stdout.write(f"Usage: {s.usage}\n")
                if (len(formatted_long_desc) > 0):
                    self.stdout.write(f"{formatted_long_desc}\n")
            return help_fn

        help_method: Callable = make_help(spec)
        setattr(cls, f"help_{spec.name}", help_method)
        for alias in spec.aliases:
            setattr(cls, f"help_{alias}", help_method)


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
    def callback_breakpoint(shell: "Shell", args: list) -> None:
        shell.breakpoints.add(args[0])
        shell.stdout.write(f"Breakpoint set at {args[0]:#06x}\n")


    @staticmethod
    def callback_delete(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            shell.breakpoints.clear()
            shell.stdout.write("All breakpoints cleared.\n")
        else:
            shell.breakpoints.discard(args[0])
            shell.stdout.write(f"Breakpoint at {args[0]:#06x} removed.\n")


    @staticmethod
    def callback_info(shell: "Shell", args: list) -> None:
        if (args[0] in ("registers", "reg", "r")):
            CommandCallbacks.callback_info_registers(shell)
        elif (args[0] in ("breakpoints", "break", "b")):
            CommandCallbacks.callback_info_breakpoints(shell)
        else:
            shell.stdout.write(f"No info for '{args[0]}'\n")


    @staticmethod
    def callback_info_registers(shell: "Shell") -> None:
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
    def callback_info_breakpoints(shell: "Shell") -> None:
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
    def callback_quit(shell: "Shell", _: list) -> None:
        readline.write_history_file(HISTORY_FILE)
        shell.stdout.write("Goodbye.\n")
        return True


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
        if (len(parts) != 2):
            raise ValueError(f"Address range '{string}' is not <start>,<stop> or <start>,<+count>")

        start: int = CommandTypes.symbol(shell, parts[0])
        if (parts[1].startswith("+")):
            count: int = CommandTypes.integer(shell, parts[1][1:])
            stop: int = start + count
        else:
            stop: int = CommandTypes.symbol(shell, parts[1])

        return (start, stop)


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
        last_optional = True,
        last_default  = None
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
        callback      = CommandCallbacks.callback_delete,
        usage         = "delete [addr|sym]",
        short_desc    = "Remove a breakpoint.",
        long_desc     = ("Breakpoints may be deleted either by specifying an absolute address in "
                         "memory of an existing breakpoint or by specifying the name of a symbol "
                         "imported via `symbol-file'. Specifying a symbol will cause a lookup "
                         "of that symbol's address (if imported) and then an attempt to delete "
                         "a breakpoint with that address."
                         "\n\n"
                         "All breakpoints can be deleted by specifying `delete' with no "
                         "arguments. If the specified breakpoint address does not exist, nothing "
                         "will happen to remaining breakpoints."),
        arg_types     = [CommandTypes.symbol],
        last_optional = True
    ),
    Command(
        name       = "info",
        aliases    = ["i"],
        callback   = CommandCallbacks.callback_info,
        usage      = "info <topic>",
        short_desc = "Display simulator state.",
        long_desc  = ("\033[1minfo breakpoints\033[0m -- Display the list of active breakpoints."
                      "\n"
                      "\033[1minfo registers\033[0m -- Display the contents of all registers."),
        arg_types  = [CommandTypes.string]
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
