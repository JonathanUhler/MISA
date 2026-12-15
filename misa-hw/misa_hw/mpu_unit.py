from amaranth import Array, C, Cat, Module, Signal, Value
from amaranth.lib.wiring import Component, In, Out

from .grammar import MpucfField
from .init import MpuInit


REGION_BITS: int = 0xFFFF ^ MpucfField.INDEX


class MpuUnit(Component):

    write_data: In(16)
    write_enable: In(1)
    query_addr: In(16)

    read_data: Out(16)
    query_caps: Out(3)


    def __init__(self, init_data: MpuInit = None):
        init_data = init_data or MpuInit()
        self.regions: Array = Array([
            Signal(16, init = region & REGION_BITS) for region in init_data.regions
        ])
        self.index: Signal = Signal(2, init = init_data.index)
        super().__init__()


    def contains(self, region: Value) -> Value:
        compared: Value = (C(0xFF, 8) << MpucfField.SIZE.slice(region))[0:8]
        differing: Value = self.query_addr[8:16] ^ MpucfField.BASE.slice(region)
        return (differing & compared) == 0


    def elaborate(self, platform: object) -> Module:
        m: Module = Module()

        selected: Value = self.regions[self.index]
        m.d.comb += self.read_data.eq(Cat(
            MpucfField.CAPS.slice(selected), self.index,
            MpucfField.SIZE.slice(selected), MpucfField.BASE.slice(selected)
        ))

        m.d.comb += self.query_caps.eq(0b000)
        for index in reversed(range(len(self.regions))):
            with m.If(self.contains(self.regions[index])):
                m.d.comb += self.query_caps.eq(MpucfField.CAPS.slice(self.regions[index]))

        written: Value = MpucfField.INDEX.slice(self.write_data)
        with m.If(self.write_enable):
            m.d.sync += [
                self.regions[written].eq(self.write_data & REGION_BITS),
                self.index.eq(written)
            ]

        return m
