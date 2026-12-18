from enum import StrEnum

from amaranth import C, Cat, ClockDomain, ClockSignal, Module, Mux, ResetSignal, Signal, Value
from amaranth.lib.cdc import FFSynchronizer
from amaranth.lib.enum import IntEnum
from amaranth.lib.wiring import Component, In, Out

from .grammar import CntxtField
from .init import CoreInit
from .misa_core import MisaCore
from .qspi_controller import TCEM_PRESETS, ChipSelect, QspiController


# These are a property of the Pmod's architecture/PCB, and cannot be chosen.
UIO_SCK: int = 3
UIO_SD: tuple = (1, 2, 4, 5)
UIO_CS: dict = {ChipSelect.FLASH: 0, ChipSelect.RAM_A: 6, ChipSelect.RAM_B: 7}

# Fields of the memory settings, which are latched from SD3:SD0 while rst_n is low.
SETTING_READ_DELAY: slice = slice(0, 2)
SETTING_TCEM_PRESET: slice = slice(2, 4)

UI_INTERRUPT: int = 0
UI_BUS_GRANTED: int = 1
UI_DEVICE_SELECT: slice = slice(2, 4)
UI_VIEW: slice = slice(4, 7)
UI_PAUSE: int = 7

# The flip-flops that the ui_in bits with a synchronizer (bus_granted and pause) pass through.
SYNC_STAGES: int = 2

DEVICE_SELECT_DECODE: tuple = (
    ChipSelect.RAM_A, ChipSelect.RAM_B, ChipSelect.FLASH, ChipSelect.RAM_A
)


class DiagView(IntEnum, shape = 3):
    CORE_STATUS   = 0
    CAUSE_LO      = 1
    CAUSE_HI      = 2
    MEMORY_STATUS = 3
    PC_LO         = 4
    PC_HI         = 5
    FAULT_LO      = 6
    FAULT_HI      = 7


class ViewField(StrEnum):
    CORE_STATE    = "CORE_STATE"
    IN_SC         = "IN_SC"
    IN_IR         = "IN_IR"
    PEND_IR       = "PEND_IR"
    CAUSE_LO      = "CAUSE_LO"
    CAUSE_HI      = "CAUSE_HI"
    QSPI_STATE    = "QSPI_STATE"
    DEVICE_SELECT = "DEVICE_SELECT"
    BUS_CLAIM     = "BUS_CLAIM"
    RING          = "RING"
    PC_LO         = "PC_LO"
    PC_HI         = "PC_HI"
    FAULT_LO      = "FAULT_LO"
    FAULT_HI      = "FAULT_HI"


class TtUmMisa(Component):

    ui_in: In(8)
    uio_in: In(8)
    ena: In(1)  # Required for Tiny Tapeout, but never used
    clk: In(1)
    rst_n: In(1)

    uo_out: Out(8)
    uio_out: Out(8)
    uio_oe: Out(8)


    def __init__(self, init_data: CoreInit = None, reset_extns: int = None,
                 tcem_presets: tuple = TCEM_PRESETS):
        self.misa_core: MisaCore = MisaCore(init_data, reset_extns)
        self.qspi_controller: QspiController = QspiController(tcem_presets)
        super().__init__()


    def elaborate(self, platform: object) -> Module:
        m: Module = Module()

        self.elaborate_clocking(m)

        m.submodules.misa_core = self.misa_core
        m.submodules.qspi_controller = self.qspi_controller

        self.elaborate_memory_bus(m)
        self.elaborate_run_control(m)
        self.elaborate_settings(m)
        self.elaborate_pmod(m)
        self.elaborate_views(m)

        return m


    def elaborate_clocking(self, m: Module) -> None:
        m.domains.sync = ClockDomain()
        m.d.comb += [
            ClockSignal("sync").eq(self.clk),
            ResetSignal("sync").eq(~self.rst_n)
        ]


    def elaborate_memory_bus(self, m: Module) -> None:
        m.d.comb += [
            self.qspi_controller.mem_addr.eq(self.misa_core.mem_addr),
            self.qspi_controller.mem_write_data.eq(self.misa_core.mem_write_data),
            self.qspi_controller.mem_write_enable.eq(self.misa_core.mem_write_enable),
            self.qspi_controller.mem_request.eq(self.misa_core.mem_request),
            self.qspi_controller.mem_fetch.eq(self.misa_core.mem_fetch),

            self.misa_core.mem_ready.eq(self.qspi_controller.mem_ready),
            self.misa_core.mem_read_data.eq(self.qspi_controller.mem_read_data),
            self.misa_core.mem_mapped.eq(self.qspi_controller.mem_mapped),
            self.misa_core.mem_caps.eq(self.qspi_controller.mem_caps),

            self.misa_core.interrupt.eq(self.ui_in[UI_INTERRUPT])
        ]

        m.submodules.bus_granted_sync = FFSynchronizer(
            self.ui_in[UI_BUS_GRANTED], self.qspi_controller.bus_granted, init = 0,
            stages = SYNC_STAGES
        )


    def elaborate_run_control(self, m: Module) -> None:
        m.submodules.pause_sync = FFSynchronizer(
            self.ui_in[UI_PAUSE], self.misa_core.pause, init = 0, stages = SYNC_STAGES
        )


    def sd_lines(self) -> Value:
        return Cat(*[self.uio_in[pin] for pin in UIO_SD])


    def elaborate_settings(self, m: Module) -> None:
        self.settings: Signal = Signal(len(UIO_SD), reset_less = True)
        with m.If(~self.rst_n):
            m.d.sync += self.settings.eq(self.sd_lines())

        m.d.comb += [
            self.qspi_controller.read_delay.eq(self.settings[SETTING_READ_DELAY]),
            self.qspi_controller.tcem_preset.eq(self.settings[SETTING_TCEM_PRESET])
        ]


    def elaborate_pmod(self, m: Module) -> None:
        with m.Switch(self.ui_in[UI_DEVICE_SELECT]):
            for code, selected in enumerate(DEVICE_SELECT_DECODE):
                with m.Case(code):
                    m.d.comb += self.qspi_controller.device_select.eq(selected)

        value: list = [C(0, 1)] * len(self.uio_out)
        drive: list = [C(0, 1)] * len(self.uio_oe)

        value[UIO_SCK], drive[UIO_SCK] = self.qspi_controller.sck, C(1, 1)
        for select, pin in UIO_CS.items():
            value[pin], drive[pin] = self.qspi_controller.cs_n[select], C(1, 1)
        for index, pin in enumerate(UIO_SD):
            value[pin], drive[pin] = \
                self.qspi_controller.sd_o[index], self.qspi_controller.sd_oe[index]

        m.d.comb += [
            self.uio_out.eq(Cat(*value)),
            self.uio_oe.eq(Mux(self.qspi_controller.bus_claim, Cat(*drive), 0)),
            self.qspi_controller.sd_i.eq(self.sd_lines())
        ]


    def view_fields(self) -> dict:
        core: MisaCore = self.misa_core
        qspi: QspiController = self.qspi_controller
        return {
            DiagView.CORE_STATUS: (
                (ViewField.CORE_STATE, core.state_data),
                (ViewField.IN_SC, core.cntxt_data[CntxtField.IN_SC.bit_index()]),
                (ViewField.IN_IR, core.cntxt_data[CntxtField.IN_IR.bit_index()]),
                (ViewField.PEND_IR, core.cntxt_data[CntxtField.PEND_IR.bit_index()])
            ),
            DiagView.CAUSE_LO: ((ViewField.CAUSE_LO, core.cause_data[0:8]),),
            DiagView.CAUSE_HI: ((ViewField.CAUSE_HI, core.cause_data[8:16]),),
            DiagView.MEMORY_STATUS: (
                (ViewField.QSPI_STATE, qspi.state_data),
                (ViewField.DEVICE_SELECT, qspi.device_select),
                (ViewField.BUS_CLAIM, qspi.bus_claim),
                (ViewField.RING, core.cntxt_data[CntxtField.RING.bit_index()])
            ),
            DiagView.PC_LO: ((ViewField.PC_LO, core.pc_data[0:8]),),
            DiagView.PC_HI: ((ViewField.PC_HI, core.pc_data[8:16]),),
            DiagView.FAULT_LO: ((ViewField.FAULT_LO, core.fault_data[0:8]),),
            DiagView.FAULT_HI: ((ViewField.FAULT_HI, core.fault_data[8:16]),)
        }


    def elaborate_views(self, m: Module) -> None:
        with m.Switch(self.ui_in[UI_VIEW]):
            for view, fields in self.view_fields().items():
                value: Value = Cat(*[field_value for _, field_value in fields])
                assert len(value) == len(self.uo_out), \
                    f"TtUmMisa: view {view.name} is {len(value)} bits, not {len(self.uo_out)}"
                with m.Case(view):
                    m.d.comb += self.uo_out.eq(value)
