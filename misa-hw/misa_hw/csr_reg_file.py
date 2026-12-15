from amaranth import Cat, Module, Mux, Signal, Value
from amaranth.lib.wiring import Component, In, Out

from .grammar import CAUSE_IMPLEMENTED, CNTXT_IMPLEMENTED, CntxtField, CsrReg, Extn
from .init import CsrRegInit, MpuInit
from .mpu_unit import MpuUnit


def cntxt_write_mask(extns: Value) -> Value:
    syscall: Value = (extns & Extn.SYSCALL).any()
    privilege: Value = (extns & Extn.PRIVILEGE).any()
    interrupt: Value = (extns & Extn.INTERRUPT).any()

    return (
        Mux(privilege, CntxtField.RING, 0) |
        Mux(interrupt, CntxtField.EN_IR | CntxtField.FLAGS_IR | CntxtField.IN_IR, 0) |
        Mux(interrupt & privilege, CntxtField.RING_IR, 0) |
        Mux(syscall & privilege, CntxtField.RING_SC, 0) |
        Mux(syscall, CntxtField.IN_SC, 0)
    )


class CsrRegFile(Component):

    read_csr_reg: In(CsrReg, init = CsrReg.SADDR)
    write_csr_reg: In(CsrReg, init = CsrReg.SADDR)
    write_data: In(16)
    write_enable: In(1)
    mpu_query_addr: In(16)
    pend_ir: In(1)
    trap_cause_data: In(16)
    trap_cause_enable: In(1)
    trap_fault_data: In(16)
    trap_fault_enable: In(1)

    read_data: Out(16)
    saddr_data: Out(16)
    flags_data: Out(4)
    cause_data: Out(16)
    extns_data: Out(4)
    fault_data: Out(16)
    cntxt_data: Out(16)
    mpu_caps: Out(3)


    def __init__(self, init_data: CsrRegInit = None, mpu_init: MpuInit = None):
        init_data = init_data or CsrRegInit()
        self.mpu_unit: MpuUnit = MpuUnit(mpu_init)
        self.saddr: Signal = Signal(16, init = init_data.saddr)
        self.raddr: Signal = Signal(16, init = init_data.raddr)
        self.flags: Signal = Signal(4, init = init_data.flags)
        self.cause: Signal = Signal(16, init = init_data.cause & CAUSE_IMPLEMENTED)
        self.extns: Signal = Signal(4, init = init_data.extns)
        self.fault: Signal = Signal(16, init = init_data.fault)
        self.retsc: Signal = Signal(16, init = init_data.retsc)
        self.retir: Signal = Signal(16, init = init_data.retir)
        self.rscir: Signal = Signal(16, init = init_data.rscir)
        self.cntxt: Signal = Signal(
            16, init = init_data.cntxt & (CNTXT_IMPLEMENTED & ~CntxtField.PEND_IR)
        )
        super().__init__()


    def elaborate(self, platform: object) -> Module:
        m: Module = Module()

        m.submodules.mpu_unit = self.mpu_unit
        m.d.comb += [
            self.mpu_unit.query_addr.eq(self.mpu_query_addr),
            self.mpu_caps.eq(self.mpu_unit.query_caps)
        ]

        cntxt_view: Value = Cat(self.cntxt[0:2], self.pend_ir, self.cntxt[3:16])
        cntxt_mask: Signal = Signal(16)
        m.d.comb += cntxt_mask.eq(cntxt_write_mask(self.extns))

        with m.Switch(self.read_csr_reg):
            with m.Case(CsrReg.SADDR):
                m.d.comb += self.read_data.eq(self.saddr)
            with m.Case(CsrReg.RADDR):
                m.d.comb += self.read_data.eq(self.raddr)
            with m.Case(CsrReg.FLAGS):
                m.d.comb += self.read_data.eq(self.flags)
            with m.Case(CsrReg.CAUSE):
                m.d.comb += self.read_data.eq(self.cause)
            with m.Case(CsrReg.EXTNS):
                m.d.comb += self.read_data.eq(self.extns)
            with m.Case(CsrReg.FAULT):
                m.d.comb += self.read_data.eq(self.fault)
            with m.Case(CsrReg.RETSC):
                m.d.comb += self.read_data.eq(self.retsc)
            with m.Case(CsrReg.RETIR):
                m.d.comb += self.read_data.eq(self.retir)
            with m.Case(CsrReg.RSCIR):
                m.d.comb += self.read_data.eq(self.rscir)
            with m.Case(CsrReg.MPUCF):
                m.d.comb += self.read_data.eq(self.mpu_unit.read_data)
            with m.Case(CsrReg.CNTXT):
                m.d.comb += self.read_data.eq(cntxt_view)

        with m.If(self.write_enable):
            with m.Switch(self.write_csr_reg):
                with m.Case(CsrReg.SADDR):
                    m.d.sync += self.saddr.eq(self.write_data)
                with m.Case(CsrReg.RADDR):
                    m.d.sync += self.raddr.eq(self.write_data)
                with m.Case(CsrReg.FLAGS):
                    m.d.sync += self.flags.eq(self.write_data)
                with m.Case(CsrReg.CAUSE):
                    m.d.sync += self.cause.eq(self.write_data & CAUSE_IMPLEMENTED)
                with m.Case(CsrReg.EXTNS):
                    with m.If(self.extns & Extn.DYNAMICHW):
                        m.d.sync += self.extns.eq(Cat(0b1, self.write_data[1:4]))
                with m.Case(CsrReg.FAULT):
                    m.d.sync += self.fault.eq(self.write_data)
                with m.Case(CsrReg.RETSC):
                    m.d.sync += self.retsc.eq(self.write_data)
                with m.Case(CsrReg.RETIR):
                    m.d.sync += self.retir.eq(self.write_data)
                with m.Case(CsrReg.RSCIR):
                    m.d.sync += self.rscir.eq(self.write_data)
                with m.Case(CsrReg.MPUCF):
                    m.d.comb += [
                        self.mpu_unit.write_data.eq(self.write_data),
                        self.mpu_unit.write_enable.eq(1)
                    ]
                with m.Case(CsrReg.CNTXT):
                    m.d.sync += self.cntxt.eq(
                        (self.cntxt & ~cntxt_mask) | (self.write_data & cntxt_mask)
                    )

        with m.If(self.trap_cause_enable):
            m.d.sync += self.cause.eq(self.trap_cause_data & CAUSE_IMPLEMENTED)
        with m.If(self.trap_fault_enable):
            m.d.sync += self.fault.eq(self.trap_fault_data)

        m.d.comb += [
            self.saddr_data.eq(self.saddr),
            self.flags_data.eq(self.flags),
            self.cause_data.eq(self.cause),
            self.extns_data.eq(self.extns),
            self.fault_data.eq(self.fault),
            self.cntxt_data.eq(cntxt_view)
        ]

        return m
