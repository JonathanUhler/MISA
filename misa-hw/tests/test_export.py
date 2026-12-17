import re
from pathlib import Path

from amaranth.sim import Simulator
from pytest import fixture, raises

from misa_hw.export import ExportError, board_constants, elaborate_verilog, read_tt_info
from misa_hw.misa_core import CORE_STATE_CODES, CoreState
from misa_hw.qspi_controller import QSPI_STATE_CODES, TCEM_PRESETS, ChipSelect, QspiState
from misa_hw.tt_um_misa import (
    DEVICE_SELECT_DECODE, UI_DEVICE_SELECT, UI_VIEW, UIO_CS, UIO_SD, DiagView, TtUmMisa
)


TOP_MODULE: str = "tt_um_export_test"

TT_PORTS: dict = {
    "ui_in": ("input", 8),
    "uo_out": ("output", 8),
    "uio_in": ("input", 8),
    "uio_out": ("output", 8),
    "uio_oe": ("output", 8),
    "ena": ("input", 1),
    "clk": ("input", 1),
    "rst_n": ("input", 1)
}

MODULE_NAME: re.Pattern = re.compile(r"^module\s+\\?([^\s(]+)", re.MULTILINE)
PORT: re.Pattern = re.compile(r"^\s*(input|output|inout)\s+(?:\[(\d+):0\]\s+)?(\w+);", re.MULTILINE)

HALF_PERIOD: float = 1e-7
RESET_CYCLES: int = 4
SETTLE_CYCLES: int = 10


@fixture(scope = "module")
def verilog_text() -> str:
    return elaborate_verilog(TOP_MODULE)


@fixture(scope = "module")
def constants() -> dict:
    namespace: dict = {}
    exec(board_constants(), namespace)
    return namespace


def top_module_body(text: str) -> str:
    start: int = text.index(f"module {TOP_MODULE}(")
    return text[start:text.index("endmodule", start)]


def write_info(tt_dir: Path, sources: list) -> None:
    lines: list = [
        "project:",
        f'  top_module: "{TOP_MODULE}"',
        "  source_files:",
        *[f'    - "{source}"' for source in sources]
    ]
    (tt_dir / "info.yaml").write_text("\n".join(lines) + "\n")


def class_members(namespace: dict, name: str) -> dict:
    return {
        member: value for member, value in vars(namespace[name]).items()
        if not member.startswith("_")
    }


def view_field(constants: dict, view: int, name: str, value: int) -> int:
    for field, shift, width in constants["VIEW_FIELDS"][view]:
        if (field == name):
            return (value >> shift) & ((1 << width) - 1)
    raise KeyError(f"view {view} has no field {name}")


def test_the_top_module_has_exactly_the_tiny_tapeout_ports(verilog_text: str) -> None:
    ports: dict = {}
    for direction, msb, name in PORT.findall(top_module_body(verilog_text)):
        ports[name] = (direction, int(msb) + 1 if (msb) else 1)
    assert ports == TT_PORTS


def test_every_module_name_starts_with_the_top_module_name(verilog_text: str) -> None:
    names: list = MODULE_NAME.findall(verilog_text)
    assert TOP_MODULE in names
    assert [name for name in names if not name.startswith(TOP_MODULE)] == [], \
        "a module name without the top module's prefix could collide with another TT project"


def test_the_verilog_has_no_source_location_attributes(verilog_text: str) -> None:
    assert "src =" not in verilog_text, "emit_src leaked absolute paths into the Verilog"


def test_the_tt_info_names_the_top_module_and_its_source(tmp_path: Path) -> None:
    write_info(tmp_path, ["design.v"])
    assert read_tt_info(tmp_path) == (TOP_MODULE, tmp_path / "src" / "design.v")


def test_the_tt_info_must_name_exactly_one_source(tmp_path: Path) -> None:
    write_info(tmp_path, ["a.v", "b.v"])
    with raises(ExportError, match = "exactly one source file"):
        read_tt_info(tmp_path)


def test_the_board_constants_match_the_hardware_tables(constants: dict) -> None:
    assert constants["UI_DEVICE_SELECT_SHIFT"] == UI_DEVICE_SELECT.start
    assert constants["UI_VIEW_SHIFT"] == UI_VIEW.start
    assert constants["UI_VIEW_WIDTH"] == UI_VIEW.stop - UI_VIEW.start
    assert constants["UIO_SD"] == UIO_SD
    assert constants["UIO_CS"] == UIO_CS
    assert constants["DEVICE_SELECT_DECODE"] == DEVICE_SELECT_DECODE
    assert constants["TCEM_PRESETS"] == TCEM_PRESETS
    assert class_members(constants, "ChipSelect") == {cs.name: cs.value for cs in ChipSelect}
    assert class_members(constants, "DiagView") == {view.name: view.value for view in DiagView}
    assert class_members(constants, "CoreState") == \
        {state.name: code for state, code in CORE_STATE_CODES.items()}
    assert class_members(constants, "QspiState") == \
        {state.name: code for state, code in QSPI_STATE_CODES.items()}
    assert constants["CORE_STATE_NAMES"] == \
        {code: state.name for state, code in CORE_STATE_CODES.items()}
    assert constants["QSPI_STATE_NAMES"] == \
        {code: state.name for state, code in QSPI_STATE_CODES.items()}
    for view in DiagView:
        widths: list = [width for _, _, width in constants["VIEW_FIELDS"][view]]
        assert sum(widths) == TT_PORTS["uo_out"][1], f"the {view.name} fields are not one byte"


def test_the_board_constants_decode_the_views_the_design_shows(constants: dict) -> None:
    top: TtUmMisa = TtUmMisa()
    views: type = constants["DiagView"]
    shown: dict = {}

    async def clock(ctx: object) -> None:
        ctx.set(top.clk, 1)
        await ctx.delay(HALF_PERIOD)
        ctx.set(top.clk, 0)
        await ctx.delay(HALF_PERIOD)

    async def show(ctx: object, view: int, device_select: int) -> int:
        ctx.set(top.ui_in, (view << constants["UI_VIEW_SHIFT"])
                | (device_select << constants["UI_DEVICE_SELECT_SHIFT"]))
        await ctx.delay(HALF_PERIOD)
        return ctx.get(top.uo_out)

    async def bench(ctx: object) -> None:
        ctx.set(top.rst_n, 0)
        for _ in range(RESET_CYCLES):
            await clock(ctx)
        ctx.set(top.rst_n, 1)
        for _ in range(SETTLE_CYCLES):
            await clock(ctx)

        core_status: int = await show(ctx, views.CORE_STATUS, 0)
        shown["core"] = constants["CORE_STATE_NAMES"][
            view_field(constants, views.CORE_STATUS, "CORE_STATE", core_status)
        ]
        for code in range(len(DEVICE_SELECT_DECODE)):
            status: int = await show(ctx, views.MEMORY_STATUS, code)
            shown[code] = (
                constants["QSPI_STATE_NAMES"][
                    view_field(constants, views.MEMORY_STATUS, "QSPI_STATE", status)
                ],
                view_field(constants, views.MEMORY_STATUS, "DEVICE_SELECT", status),
                view_field(constants, views.MEMORY_STATUS, "BUS_CLAIM", status)
            )

    simulator: Simulator = Simulator(top)
    simulator.add_testbench(bench)
    simulator.run()

    assert shown.pop("core") == CoreState.VECTOR_LO.name, \
        "without the bus the core should be waiting on the reset vector"
    assert shown == {
        code: (QspiState.BUS_RELEASED.name, selected, 0)
        for code, selected in enumerate(DEVICE_SELECT_DECODE)
    }
