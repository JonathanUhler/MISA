import re
from pathlib import Path

from amaranth.sim import Simulator
from pytest import fixture, mark, raises

from misa_hw.export import ExportError, board_constants, elaborate_verilog, read_tt_info
from misa_hw.misa_core import CORE_STATE_CODES, CoreState
from misa_hw.qspi_controller import (
    ADDR_PERIODS, BYTE_PERIODS, CMD_PERIODS, PAGE_BITS, QSPI_STATE_CODES, TCEM_MIN_CLOCKS_HZ,
    TCEM_NS, TCEM_PRESETS, WAIT_PERIODS, ChipSelect, QspiCmd, QspiState, ReadDelay
)
from misa_hw.tt_um_misa import (
    DEVICE_SELECT_DECODE, SETTING_READ_DELAY, SETTING_TCEM_PRESET, SYNC_STAGES, UI_BUS_GRANTED,
    UI_DEVICE_SELECT, UI_INTERRUPT, UI_PAUSE, UI_VIEW, UIO_CS, UIO_SCK, UIO_SD, DiagView,
    TtUmMisa, ViewField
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

BOARD_CLOCK_HZ: int = 12_345_678

# The keywords of each generated packer, with the bits the hardware reads each from, and the width
# of the bus that the fields should exactly fill.
PACKERS: dict = {
    "inputs": ({
        "interrupt": UI_INTERRUPT,
        "bus_granted": UI_BUS_GRANTED,
        "device_select": UI_DEVICE_SELECT,
        "view": UI_VIEW,
        "pause": UI_PAUSE
    }, TT_PORTS["ui_in"][1]),
    "settings": ({
        "read_delay": SETTING_READ_DELAY,
        "tcem_preset": SETTING_TCEM_PRESET
    }, len(UIO_SD))
}


@fixture(scope = "module")
def verilog_text() -> str:
    return elaborate_verilog(TOP_MODULE)


@fixture(scope = "module")
def constants() -> dict:
    namespace: dict = {}
    exec(board_constants(BOARD_CLOCK_HZ), namespace)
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


UIO_PIN_MEMBERS: dict = {
    "SCK": UIO_SCK,
    **{f"SD{index}": pin for index, pin in enumerate(UIO_SD)},
    **{f"CS_{select.name}": pin for select, pin in UIO_CS.items()}
}

NAMED_CLASSES: dict = {
    "UioPin": UIO_PIN_MEMBERS,
    "DiagView": {view.name: view.value for view in DiagView},
    "CoreState": {state.name: code for state, code in CORE_STATE_CODES.items()},
    "QspiState": {state.name: code for state, code in QSPI_STATE_CODES.items()}
}


def class_members(namespace: dict, name: str) -> dict:
    return {
        member: value for member, value in vars(namespace[name]).items()
        if not member.startswith("_") and isinstance(value, (int, str))
    }


def bit_slice(bits: object) -> slice:
    return bits if isinstance(bits, slice) else slice(bits, bits + 1)


def sd_pins(settings: int) -> int:
    return sum(((settings >> index) & 1) << pin for index, pin in enumerate(UIO_SD))


async def clock(ctx: object, top: TtUmMisa) -> None:
    ctx.set(top.clk, 1)
    await ctx.delay(HALF_PERIOD)
    ctx.set(top.clk, 0)
    await ctx.delay(HALF_PERIOD)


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
    assert class_members(constants, "InputPin") == {
        "INTERRUPT": UI_INTERRUPT,
        "BUS_GRANTED": UI_BUS_GRANTED,
        "DEVICE_SELECT_SHIFT": UI_DEVICE_SELECT.start,
        "DEVICE_SELECT_WIDTH": UI_DEVICE_SELECT.stop - UI_DEVICE_SELECT.start,
        "VIEW_SHIFT": UI_VIEW.start,
        "VIEW_WIDTH": UI_VIEW.stop - UI_VIEW.start,
        "PAUSE": UI_PAUSE
    }
    assert class_members(constants, "SettingsPin") == {
        "READ_DELAY_SHIFT": SETTING_READ_DELAY.start,
        "READ_DELAY_WIDTH": SETTING_READ_DELAY.stop - SETTING_READ_DELAY.start,
        "TCEM_PRESET_SHIFT": SETTING_TCEM_PRESET.start,
        "TCEM_PRESET_WIDTH": SETTING_TCEM_PRESET.stop - SETTING_TCEM_PRESET.start
    }
    assert constants["CLOCK_HZ"] == BOARD_CLOCK_HZ
    assert constants["SYNC_STAGES"] == SYNC_STAGES
    assert constants["PAGE_BITS"] == PAGE_BITS
    assert constants["TCEM_NS"] == TCEM_NS
    assert constants["UIO_SD"] == UIO_SD
    assert constants["UIO_CS"] == UIO_CS
    assert class_members(constants, "QspiDelayPeriods") == {
        "CMD": CMD_PERIODS, "ADDR": ADDR_PERIODS, "WAIT": WAIT_PERIODS, "BYTE": BYTE_PERIODS
    }
    assert class_members(constants, "TcemPreset") == {
        "CLK_FREQ_4_5": 0, "CLK_FREQ_12": 1, "CLK_FREQ_25": 2, "CLK_FREQ_50": 3,
        "SCK_PERIODS_18": 0, "SCK_PERIODS_48": 1, "SCK_PERIODS_100": 2, "SCK_PERIODS_200": 3
    }
    assert class_members(constants, "ChipSelect") == {cs.name: cs.value for cs in ChipSelect}
    assert class_members(constants, "QspiCmd") == {cmd.name: cmd.value for cmd in QspiCmd}
    assert class_members(constants, "ViewField") == {field.name: field.value for field in ViewField}
    for view in DiagView:
        widths: list = [width for _, _, width in constants["VIEW_FIELDS"][view]]
        assert sum(widths) == TT_PORTS["uo_out"][1], f"the {view.name} fields are not one byte"


@mark.parametrize("name", NAMED_CLASSES)
def test_each_named_class_maps_between_its_values_and_names(constants: dict, name: str) -> None:
    named: type = constants[name]
    members: dict = NAMED_CLASSES[name]
    assert class_members(constants, name) == members
    assert named.values() == tuple(sorted(members.values()))
    for member, value in members.items():
        assert named.name(value) == member
        assert named.from_name(member) == value
    with raises(KeyError):
        named.name(max(members.values()) + 1)
    with raises(KeyError):
        named.from_name("name")


def test_the_lookup_methods_match_the_hardware_tables(constants: dict) -> None:
    from_device_select: object = constants["ChipSelect"].from_device_select
    sck_periods: object = constants["TcemPreset"].sck_periods
    min_clock_hz: object = constants["TcemPreset"].min_clock_hz
    assert [from_device_select(code) for code in range(len(DEVICE_SELECT_DECODE))] == \
        list(DEVICE_SELECT_DECODE)
    assert [sck_periods(preset) for preset in range(len(TCEM_PRESETS))] == list(TCEM_PRESETS)
    assert [min_clock_hz(preset) for preset in range(len(TCEM_PRESETS))] == \
        list(TCEM_MIN_CLOCKS_HZ)
    for lookup, size in ((from_device_select, len(DEVICE_SELECT_DECODE)),
                         (sck_periods, len(TCEM_PRESETS)),
                         (min_clock_hz, len(TCEM_PRESETS))):
        for argument in (-1, size):
            with raises(KeyError):
                lookup(argument)


@mark.parametrize("function", PACKERS)
def test_each_packer_keyword_fills_the_bits_the_hardware_reads(constants: dict,
                                                               function: str) -> None:
    keywords, width = PACKERS[function]
    pack: object = constants[function]
    covered: int = 0
    for keyword, bits in keywords.items():
        field: slice = bit_slice(bits)
        ones: int = (1 << (field.stop - field.start)) - 1
        assert pack(**{keyword: 1}) == 1 << field.start, keyword
        assert pack(**{keyword: ones}) == ones << field.start, keyword
        assert covered & (ones << field.start) == 0, f"{keyword} overlaps another field"
        covered |= ones << field.start
    assert pack() == 0
    assert covered == (1 << width) - 1, f"the {function} fields leave bits unassigned"


@mark.parametrize("function", PACKERS)
def test_each_packer_keyword_rejects_values_that_do_not_fit(constants: dict,
                                                            function: str) -> None:
    for keyword, bits in PACKERS[function][0].items():
        field: slice = bit_slice(bits)
        too_wide: int = 1 << (field.stop - field.start)
        with raises(ValueError, match = f"{keyword} = {too_wide} does not fit"):
            constants[function](**{keyword: too_wide})
        with raises(ValueError, match = f"{keyword} = -1 does not fit"):
            constants[function](**{keyword: -1})


def test_the_packers_take_only_keywords(constants: dict) -> None:
    with raises(TypeError):
        constants["inputs"](1)
    with raises(TypeError):
        constants["settings"](preset = 1)


def test_the_board_constants_decode_the_views_the_design_shows(constants: dict) -> None:
    top: TtUmMisa = TtUmMisa()
    views: type = constants["DiagView"]
    fields: type = constants["ViewField"]
    shown: dict = {}

    async def show(ctx: object, view: int, device_select: int) -> int:
        ctx.set(top.ui_in, constants["inputs"](view = view, device_select = device_select))
        await ctx.delay(HALF_PERIOD)
        return ctx.get(top.uo_out)

    async def bench(ctx: object) -> None:
        ctx.set(top.rst_n, 0)
        for _ in range(RESET_CYCLES):
            await clock(ctx, top)
        ctx.set(top.rst_n, 1)
        for _ in range(SETTLE_CYCLES):
            await clock(ctx, top)

        shown["core"] = constants["decode_view"](
            views.CORE_STATUS, await show(ctx, views.CORE_STATUS, 0)
        )
        for code in range(len(DEVICE_SELECT_DECODE)):
            status: int = await show(ctx, views.MEMORY_STATUS, code)
            shown[code] = tuple(
                constants["view_field"](views.MEMORY_STATUS, status, field)
                for field in (fields.QSPI_STATE, fields.DEVICE_SELECT, fields.BUS_CLAIM)
            )

    simulator: Simulator = Simulator(top)
    simulator.add_testbench(bench)
    simulator.run()

    assert shown.pop("core") == \
        f"CORE_STATE={CoreState.VECTOR_LO.name} IN_SC=0x0 IN_IR=0x0 PEND_IR=0x0", \
        "without the bus the core should be waiting on the reset vector"
    assert shown == {
        code: (QSPI_STATE_CODES[QspiState.BUS_RELEASED], selected, 0)
        for code, selected in enumerate(DEVICE_SELECT_DECODE)
    }


def test_the_board_settings_are_what_the_design_latches(constants: dict) -> None:
    top: TtUmMisa = TtUmMisa()
    chosen: list = [(delay, preset) for delay in ReadDelay for preset in range(len(TCEM_PRESETS))]
    latched: list = []

    async def bench(ctx: object) -> None:
        ctx.set(top.rst_n, 0)
        for read_delay, tcem_preset in chosen:
            settings: int = constants["settings"](
                read_delay = read_delay.value, tcem_preset = tcem_preset
            )
            ctx.set(top.uio_in, sd_pins(settings))
            await clock(ctx, top)
            latched.append((ctx.get(top.qspi_controller.read_delay),
                            ctx.get(top.qspi_controller.tcem_preset)))

    simulator: Simulator = Simulator(top)
    simulator.add_testbench(bench)
    simulator.run()

    assert latched == chosen


def test_the_board_decoders_name_each_field(constants: dict) -> None:
    views: type = constants["DiagView"]
    shifts: dict = {name: shift for name, shift, _ in constants["VIEW_FIELDS"][views.MEMORY_STATUS]}
    status: int = (QSPI_STATE_CODES[QspiState.CMD] << shifts[ViewField.QSPI_STATE]) \
        | (1 << shifts[ViewField.RING])
    assert constants["decode_view"](views.MEMORY_STATUS, status) == \
        "QSPI_STATE=CMD DEVICE_SELECT=0x0 BUS_CLAIM=0x0 RING=0x1"
    assert constants["decode_view"](views.PC_HI, 0xAB) == "PC_HI=0xab"
    assert constants["decode_field"](ViewField.QSPI_STATE, 0xF) == "0xf"
    with raises(ValueError, match = "has no field PC_LO"):
        constants["view_field"](views.PC_HI, 0, ViewField.PC_LO)
