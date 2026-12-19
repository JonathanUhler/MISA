import re
import subprocess
import sys
from argparse import ArgumentParser, Namespace
from pathlib import Path

import yaml
from amaranth.back import verilog
from amaranth.hdl import Fragment

from .grammar import CntxtField, FaultKind
from .misa_core import CORE_STATE_CODES
from .qspi_controller import (
    ADDR_PERIODS, BYTE_PERIODS, CMD_PERIODS, PAGE_BITS, QSPI_STATE_CODES, TCEM_MIN_CLOCKS_HZ,
    TCEM_NS, TCEM_PRESETS, WAIT_PERIODS, ChipSelect, QspiCmd, ReadDelay
)
from .tt_um_misa import (
    DEVICE_SELECT_DECODE, SETTING_READ_DELAY, SETTING_TCEM_PRESET, SYNC_STAGES, UI_BUS_GRANTED,
    UI_DEVICE_SELECT, UI_INTERRUPT, UI_PAUSE, UI_VIEW, UIO_CS, UIO_SCK, UIO_SD, DiagView, TtUmMisa,
    ViewField
)


GENERATED_NOTICE: str = "Generated from misa-hw by misa_hw.export. Do not edit."

TT_INFO_FILE: str = "info.yaml"
TT_SOURCE_DIR: str = "src"

LINTER: str = "verilator"
LINT_OPTIONS: tuple = ("--lint-only", "-Wall", "-Wno-fatal", "-Werror-LATCH")
LINT_WARNING: re.Pattern = re.compile(r"^%Warning-([A-Z_]+):")

CONST_SHIM: tuple = (
    "try:",
    "    from micropython import const",
    "except ImportError:",
    "    def const(value):",
    "        return value"
)

UIO_PINS: int = 8
VALUE_NAME_CLASSES: dict = {
    ViewField.CORE_STATE: "CoreState",
    ViewField.QSPI_STATE: "QspiState"
}

# These classes name their values through NAMED_BASE, a base class of lookups into tables that each
# class carries, because MicroPython has no enum.
NAMED_CLASSES: tuple = ("UioPin", "DiagView", "CoreState", "QspiState")
NAMED_BASE: str = "_NamedValues"
NAMED_BASE_CLASS: str = f'''
class {NAMED_BASE}:
    _NAMES = {{}}
    _VALUES = {{}}

    @classmethod
    def name(cls, value: int) -> str:
        return cls._NAMES[value]

    @classmethod
    def from_name(cls, name: str) -> int:
        return cls._VALUES[name]

    @classmethod
    def values(cls) -> tuple:
        # MicroPython does not keep a dict's insertion order, so sort the values.
        return tuple(sorted(cls._NAMES))
'''

# Each packer is a class of bit positions, as UI_* and SETTING_* give them, and a function that
# takes every field as a keyword argument and packs them into one value.
PACKERS: tuple = (
    ("InputPin", "inputs", {
        "INTERRUPT": UI_INTERRUPT,
        "BUS_GRANTED": UI_BUS_GRANTED,
        "DEVICE_SELECT": UI_DEVICE_SELECT,
        "VIEW": UI_VIEW,
        "PAUSE": UI_PAUSE
    }),
    ("SettingsPin", "settings", {
        "READ_DELAY": SETTING_READ_DELAY,
        "TCEM_PRESET": SETTING_TCEM_PRESET
    })
)

BOARD_FUNCTIONS: str = '''
def field_bits(name: str, value: int, shift: int, width: int) -> int:
    if ((value >> width) != 0):
        raise ValueError(f"{name} = {value} does not fit in {width} bits")
    return value << shift


def view_field(view: int, value: int, name: str) -> int:
    for field, shift, width in VIEW_FIELDS[view]:
        if (field == name):
            return (value >> shift) & ((1 << width) - 1)
    raise ValueError(f"view {DiagView.name(view)} has no field {name}")


def decode_field(name: str, value: int) -> str:
    named: type = FIELD_VALUE_CLASSES.get(name)
    if (named is not None):
        try:
            return named.name(value)
        except KeyError:
            pass
    return hex(value)


def decode_view(view: int, value: int) -> str:
    fields: list = []
    for name, _, _ in VIEW_FIELDS[view]:
        fields.append(name + "=" + decode_field(name, view_field(view, value, name)))
    return " ".join(fields)
'''


class ExportError(Exception):
    pass


def read_tt_info(tt_dir: Path) -> (str, Path):
    info_path: Path = tt_dir / TT_INFO_FILE
    with open(info_path) as info_file:
        project: dict = yaml.safe_load(info_file)["project"]

    sources: list = project["source_files"]
    if (len(sources) != 1):
        raise ExportError(
            f"{info_path}: expected exactly one source file for the elaborated design, found "
            f"{len(sources)}"
        )
    return project["top_module"], tt_dir / TT_SOURCE_DIR / sources[0]


def elaborate_verilog(top_module: str) -> str:
    text: str = verilog.convert(TtUmMisa(), name = top_module, emit_src = False)
    return f"// {GENERATED_NOTICE}\n{text}"


def export_verilog(tt_dir: Path, check: bool) -> None:
    top_module, path = read_tt_info(tt_dir)
    text: str = elaborate_verilog(top_module)
    if (not check):
        path.write_text(text)
    elif (not path.exists() or path.read_text() != text):
        raise ExportError(f"{path} is out of date with misa-hw (run `make tt-verilog`)")


def lint_verilog(tt_dir: Path, log: Path) -> None:
    top_module, path = read_tt_info(tt_dir)
    command: list = [LINTER, *LINT_OPTIONS, "--top-module", top_module, str(path)]
    try:
        result: subprocess.CompletedProcess = subprocess.run(
            command, capture_output = True, text = True
        )
    except FileNotFoundError:
        raise ExportError(f"{LINTER} is not installed")

    log.parent.mkdir(parents = True, exist_ok = True)
    log.write_text(result.stdout + result.stderr)
    if (result.returncode != 0):
        print(result.stderr, end = "", file = sys.stderr)
        raise ExportError(f"{path} has lint errors")

    warnings: dict = {}
    for line in result.stderr.splitlines():
        warning: re.Match = LINT_WARNING.match(line)
        if (warning is not None):
            warnings[warning.group(1)] = warnings.get(warning.group(1), 0) + 1
    for kind, count in sorted(warnings.items()):
        print(f"{LINTER}: {count} {kind} warnings")
    print(f"{LINTER}: no errors, full output in {log}")


def const_lines(constants: dict) -> list:
    return [f"{name} = const({value})" for name, value in constants.items()]


def field_constants(name: str, bits: slice) -> dict:
    return {f"{name}_SHIFT": bits.start, f"{name}_WIDTH": bits.stop - bits.start}


def packer_members(fields: dict) -> dict:
    members: dict = {}
    for name, bits in fields.items():
        members.update(field_constants(name, bits) if isinstance(bits, slice) else {name: bits})
    return members


def packer_lines(class_name: str, function: str, fields: dict) -> list:
    parameters: str = ",\n".join([f"    {name.lower()}: int = 0" for name in fields])
    lines: list = [f"def {function}(", "    *,", parameters, ") -> int:", "    return ("]
    for index, (name, bits) in enumerate(fields.items()):
        position: str = (
            f"{class_name}.{name}_SHIFT, {class_name}.{name}_WIDTH" if isinstance(bits, slice)
            else f"{class_name}.{name}, 1"
        )
        operator: str = "| " if index > 0 else ""
        lines.append(f'        {operator}field_bits("{name.lower()}", {name.lower()}, {position})')
    return [*lines, "    )"]


def enum_members(enum: type) -> dict:
    return {member.name: member.value for member in enum}


def mhz_name(hz: int) -> str:
    return f"{hz / 1_000_000:g}".replace(".", "_")


def tcem_clock_names() -> list:
    return [f"CLK_FREQ_{mhz_name(hz)}" for hz in TCEM_MIN_CLOCKS_HZ]


def tcem_preset_members() -> dict:
    members: dict = {name: preset for preset, name in enumerate(tcem_clock_names())}
    for preset, periods in enumerate(TCEM_PRESETS):
        members[f"SCK_PERIODS_{periods}"] = preset
    return members


def lookup_method_lines(method: str, argument: str, entries: list) -> list:
    return [
        "",
        "    @staticmethod",
        f"    def {method}({argument}: int) -> int:",
        "        return {",
        *[f"            {entry}," for entry in entries],
        f"        }}[{argument}]"
    ]


def device_select_lines() -> list:
    return lookup_method_lines("from_device_select", "device_select", [
        f"{code}: ChipSelect.{select.name}" for code, select in enumerate(DEVICE_SELECT_DECODE)
    ])


def sck_periods_lines() -> list:
    return lookup_method_lines("sck_periods", "preset", [
        f"TcemPreset.{name}: {periods}" for name, periods in zip(tcem_clock_names(), TCEM_PRESETS)
    ])


def min_clock_hz_lines() -> list:
    return lookup_method_lines("min_clock_hz", "preset", [
        f"TcemPreset.{name}: {hz}" for name, hz in zip(tcem_clock_names(), TCEM_MIN_CLOCKS_HZ)
    ])


def named_lines(members: dict) -> list:
    return [
        "",
        *table_lines("_NAMES", [f'{value}: "{name}"' for name, value in members.items()], "    "),
        *table_lines("_VALUES", [f'"{name}": {value}' for name, value in members.items()], "    ")
    ]


def class_lines(name: str, members: dict, value_format: str, base: str = None) -> list:
    width: int = max(len(member) for member in members)
    lines: list = [f"class {name}:" if (base is None) else f"class {name}({base}):"]
    for member, value in members.items():
        lines.append(f"    {member.ljust(width)} = {value_format.format(value)}")
    return lines


def table_lines(name: str, entries: list, indent: str = "") -> list:
    return [
        f"{indent}{name} = {{", *[f"{indent}    {entry}," for entry in entries], f"{indent}}}"
    ]


def tuple_text(items: list) -> str:
    return f"({', '.join(items)}{',' if len(items) == 1 else ''})"


def layout_text(layout: tuple) -> str:
    return tuple_text([f'("{name}", {shift}, {width})' for name, shift, width in layout])


def uio_pin_members() -> dict:
    names: list = [None] * UIO_PINS
    names[UIO_SCK] = "SCK"
    for index, pin in enumerate(UIO_SD):
        names[pin] = f"SD{index}"
    for select, pin in UIO_CS.items():
        names[pin] = f"CS_{select.name}"
    if (None in names):
        raise ExportError(f"uio pins {[pin for pin, name in enumerate(names) if name is None]} "
                          f"have no Pmod signal")
    return {name: pin for pin, name in enumerate(names)}


def view_layouts() -> dict:
    top: TtUmMisa = TtUmMisa()
    Fragment.get(top, None)  # Only so that Amaranth does not report the hierarchy as unused.
    layouts: dict = {}
    for view, fields in top.view_fields().items():
        layout: list = []
        shift: int = 0
        for field, value in fields:
            layout.append((field.value, shift, len(value)))
            shift += len(value)
        layouts[view] = tuple(layout)
    return layouts


def board_constants(clock_hz: int) -> str:
    clocking: dict = {"CLOCK_HZ": clock_hz, "SYNC_STAGES": SYNC_STAGES}
    memory: dict = {"PAGE_BITS": PAGE_BITS, "TCEM_NS": TCEM_NS}
    uio_pins: dict = uio_pin_members()
    pin_names: dict = {pin: name for name, pin in uio_pins.items()}
    delay_periods: dict = {
        "CMD": CMD_PERIODS,
        "ADDR": ADDR_PERIODS,
        "WAIT": WAIT_PERIODS,
        "BYTE": BYTE_PERIODS
    }
    core_states: dict = {state.name: code for state, code in CORE_STATE_CODES.items()}
    qspi_states: dict = {state.name: code for state, code in QSPI_STATE_CODES.items()}
    classes: tuple = (
        *[(name, packer_members(fields), "{}") for name, _, fields in PACKERS],
        ("UioPin", uio_pins, "{}"),
        ("ChipSelect", enum_members(ChipSelect), "{}"),
        ("ReadDelay", enum_members(ReadDelay), "0b{:02b}"),
        ("TcemPreset", tcem_preset_members(), "{}"),
        ("QspiDelayPeriods", delay_periods, "{}"),
        ("QspiCmd", enum_members(QspiCmd), "0x{:02X}"),
        ("DiagView", enum_members(DiagView), "{}"),
        ("ViewField", enum_members(ViewField), '"{}"'),
        ("CoreState", core_states, "{}"),
        ("QspiState", qspi_states, "{}"),
        ("FaultKind", enum_members(FaultKind), "0b{:06b}"),
        ("CntxtField", enum_members(CntxtField), "0x{:04X}")
    )

    methods: dict = {
        "ChipSelect": device_select_lines(),
        "TcemPreset": sck_periods_lines() + min_clock_hz_lines()
    }

    lines: list = [f"# {GENERATED_NOTICE}", *CONST_SHIM, "", ""]
    lines += [*const_lines(clocking), "", *const_lines(memory)]
    lines += ["", "", *NAMED_BASE_CLASS.strip().splitlines()]
    for name, members, value_format in classes:
        named: bool = name in NAMED_CLASSES
        lines += ["", "", *class_lines(name, members, value_format, NAMED_BASE if named else None)]
        lines += [*(named_lines(members) if named else ()), *methods.get(name, ())]
    lines += ["", ""]

    lines += [f"UIO_SD = {tuple_text([f'UioPin.{pin_names[pin]}' for pin in UIO_SD])}", ""]
    lines += table_lines("UIO_CS", [
        f"ChipSelect.{cs.name}: UioPin.{pin_names[pin]}" for cs, pin in UIO_CS.items()
    ])
    lines += [""]
    lines += table_lines("VIEW_FIELDS", [
        f"DiagView.{view.name}: {layout_text(layout)}" for view, layout in view_layouts().items()
    ])                                           
    lines += ["", *table_lines("FIELD_VALUE_CLASSES", [
        f'"{field.value}": {class_name}' for field, class_name in VALUE_NAME_CLASSES.items()
    ])]
    lines += ["", "", *BOARD_FUNCTIONS.strip().splitlines()]
    for name, function, fields in PACKERS:
        lines += ["", "", *packer_lines(name, function, fields)]
    return "\n".join(lines) + "\n"


def export_constants(output: Path, clock_hz: int) -> None:
    output.parent.mkdir(parents = True, exist_ok = True)
    output.write_text(board_constants(clock_hz))


def main(argv: list = None) -> int:
    parser: ArgumentParser = ArgumentParser(
        prog = "python -m misa_hw.export",
        description = "Generates the misa-tt and board files that are derived from misa-hw."
    )
    subparsers: object = parser.add_subparsers(dest = "command", required = True)

    verilog_parser: ArgumentParser = subparsers.add_parser(
        "verilog", help = "elaborate TtUmMisa into the Verilog source that info.yaml names"
    )
    verilog_parser.add_argument("--tt-dir", type = Path, required = True, metavar = "<dir>",
                                help = "the misa-tt checkout")
    verilog_parser.add_argument("--check", action = "store_true",
                                help = "fail if the Verilog is out of date instead of writing it")
    verilog_parser.set_defaults(handler = lambda args: export_verilog(args.tt_dir, args.check))

    top_parser: ArgumentParser = subparsers.add_parser(
        "top-module", help = "print the top module name that info.yaml gives"
    )
    top_parser.add_argument("--tt-dir", type = Path, required = True, metavar = "<dir>",
                            help = "the misa-tt checkout")
    top_parser.set_defaults(handler = lambda args: print(read_tt_info(args.tt_dir)[0]))

    lint_parser: ArgumentParser = subparsers.add_parser(
        "lint", help = f"lint the elaborated Verilog with {LINTER}"
    )
    lint_parser.add_argument("--tt-dir", type = Path, required = True, metavar = "<dir>",
                             help = "the misa-tt checkout")
    lint_parser.add_argument("--log", type = Path, required = True, metavar = "<file>",
                             help = f"where to write the full {LINTER} output")
    lint_parser.set_defaults(handler = lambda args: lint_verilog(args.tt_dir, args.log))

    constants_parser: ArgumentParser = subparsers.add_parser(
        "constants", help = "write the MicroPython constants module for the board"
    )
    constants_parser.add_argument("-o", "--output", type = Path, required = True,
                                  metavar = "<file>", help = "the module to write")
    constants_parser.add_argument("--clock-hz", type = int, required = True, metavar = "<hz>",
                                  help = "the clock the board runs the design at by default")
    constants_parser.set_defaults(
        handler = lambda args: export_constants(args.output, args.clock_hz)
    )

    args: Namespace = parser.parse_args(argv)
    try:
        args.handler(args)
    except (ExportError, OSError) as error:
        print(f"{parser.prog}: error: {error}", file = sys.stderr)
        return 1
    return 0


if (__name__ == "__main__"):
    sys.exit(main())
