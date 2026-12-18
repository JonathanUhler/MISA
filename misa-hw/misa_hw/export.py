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
    ADDR_PERIODS, BYTE_PERIODS, CMD_PERIODS, PAGE_BITS, QSPI_STATE_CODES, TCEM_PRESETS,
    WAIT_PERIODS, ChipSelect, QspiCmd, ReadDelay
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
VALUE_NAME_TABLES: dict = {
    ViewField.CORE_STATE: "CORE_STATE_NAMES",
    ViewField.QSPI_STATE: "QSPI_STATE_NAMES"
}

# Each packer is a class of bit positions, as UI_* and SETTING_* give them, and a function that
# takes every field as a keyword argument and packs them into one value.
PACKERS: tuple = (
    ("Inputs", "inputs", {
        "INTERRUPT": UI_INTERRUPT,
        "BUS_GRANTED": UI_BUS_GRANTED,
        "DEVICE_SELECT": UI_DEVICE_SELECT,
        "VIEW": UI_VIEW,
        "PAUSE": UI_PAUSE
    }),
    ("Settings", "settings", {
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
    raise ValueError(f"view {VIEW_NAMES[view]} has no field {name}")


def decode_field(name: str, value: int) -> str:
    names: dict = FIELD_VALUE_NAMES.get(name)
    if (names is not None and value in names):
        return names[value]
    return hex(value)


def decode_view(view: int, value: int) -> str:
    fields: list = []
    for name, _, _ in VIEW_FIELDS[view]:
        fields.append(name + "=" + decode_field(name, view_field(view, value, name)))
    return " ".join(fields)


def decode_pads(value: int) -> str:
    return " ".join([name + "=" + str((value >> pin) & 1) for pin, name in enumerate(UIO_NAMES)])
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


def class_lines(name: str, members: dict, value_format: str) -> list:
    width: int = max(len(member) for member in members)
    lines: list = [f"class {name}:"]
    for member, value in members.items():
        lines.append(f"    {member.ljust(width)} = {value_format.format(value)}")
    return lines


def table_lines(name: str, entries: list) -> list:
    return [f"{name} = {{", *[f"    {entry}," for entry in entries], "}"]


def tuple_text(items: list) -> str:
    return f"({', '.join(items)}{',' if len(items) == 1 else ''})"


def layout_text(layout: tuple) -> str:
    return tuple_text([f'("{name}", {shift}, {width})' for name, shift, width in layout])


def names_lines(table: str, class_name: str, names: dict) -> list:
    return table_lines(table, [f'{class_name}.{name}: "{name}"' for name in names])


def uio_names() -> tuple:
    names: list = [None] * UIO_PINS
    names[UIO_SCK] = "SCK"
    for index, pin in enumerate(UIO_SD):
        names[pin] = f"SD{index}"
    for select, pin in UIO_CS.items():
        names[pin] = f"CS_{select.name}"
    if (None in names):
        raise ExportError(f"uio pins {[pin for pin, name in enumerate(names) if name is None]} "
                          f"have no Pmod signal")
    return tuple(names)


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
    pins: dict = {"UIO_SCK": UIO_SCK}
    clocking: dict = {"CLOCK_HZ": clock_hz, "SYNC_STAGES": SYNC_STAGES}
    frames: dict = {
        "CMD_PERIODS": CMD_PERIODS,
        "ADDR_PERIODS": ADDR_PERIODS,
        "WAIT_PERIODS": WAIT_PERIODS,
        "BYTE_PERIODS": BYTE_PERIODS,
        "PAGE_BITS": PAGE_BITS
    }
    core_states: dict = {state.name: code for state, code in CORE_STATE_CODES.items()}
    qspi_states: dict = {state.name: code for state, code in QSPI_STATE_CODES.items()}
    classes: tuple = (
        *[(name, packer_members(fields), "{}") for name, _, fields in PACKERS],
        ("ChipSelect", enum_members(ChipSelect), "{}"),
        ("ReadDelay", enum_members(ReadDelay), "0b{:02b}"),
        ("QspiCmd", enum_members(QspiCmd), "0x{:02X}"),
        ("DiagView", enum_members(DiagView), "{}"),
        ("ViewField", enum_members(ViewField), '"{}"'),
        ("CoreState", core_states, "{}"),
        ("QspiState", qspi_states, "{}"),
        ("FaultKind", enum_members(FaultKind), "0b{:06b}"),
        ("CntxtField", enum_members(CntxtField), "0x{:04X}")
    )

    lines: list = [f"# {GENERATED_NOTICE}", *CONST_SHIM, "", ""]
    lines += [*const_lines(pins), "", *const_lines(clocking), "", *const_lines(frames)]
    for name, members, value_format in classes:
        lines += ["", "", *class_lines(name, members, value_format)]
    lines += ["", ""]

    decode: list = [f"ChipSelect.{select.name}" for select in DEVICE_SELECT_DECODE]
    pin_names: list = [f'"{name}"' for name in uio_names()]
    lines += [f"UIO_SD = {tuple_text([str(pin) for pin in UIO_SD])}", ""]
    lines += table_lines("UIO_CS", [f"ChipSelect.{cs.name}: {pin}" for cs, pin in UIO_CS.items()])
    lines += [
        "",
        f"UIO_NAMES = {tuple_text(pin_names)}",
        f"DEVICE_SELECT_DECODE = {tuple_text(decode)}",
        f"TCEM_PRESETS = {tuple_text([str(periods) for periods in TCEM_PRESETS])}",
        ""
    ]
    lines += [*names_lines("CORE_STATE_NAMES", "CoreState", core_states), ""]
    lines += [*names_lines("QSPI_STATE_NAMES", "QspiState", qspi_states), ""]
    lines += [*names_lines("VIEW_NAMES", "DiagView", enum_members(DiagView)), ""]
    lines += table_lines("VIEW_FIELDS", [
        f"DiagView.{view.name}: {layout_text(layout)}" for view, layout in view_layouts().items()
    ])                                           
    lines += table_lines("FIELD_VALUE_NAMES", [
        f'"{field.value}": {table}' for field, table in VALUE_NAME_TABLES.items()
    ])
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
