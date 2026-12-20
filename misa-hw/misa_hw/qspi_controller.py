from enum import StrEnum

from amaranth import C, Cat, Module, Mux, Signal, Value
from amaranth.lib.enum import IntEnum
from amaranth.lib.wiring import Component, In, Out

from .grammar import AccessKind, in_vector_table


# The controller issues only WRITE and FAST_READ
class QspiCmd(IntEnum, shape = 8):
    WRITE          = 0x02
    READ           = 0x03
    FAST_READ      = 0x0B
    ENTER_QUAD     = 0x35
    QUAD_WRITE     = 0x38
    RESET_ENABLE   = 0x66
    RESET          = 0x99
    READ_ID        = 0x9F
    FAST_READ_QUAD = 0xEB


class ChipSelect(IntEnum, shape = 2):
    RAM_A = 0
    RAM_B = 1
    FLASH = 2


class ReadDelay(IntEnum, shape = 2):
    ONE   = 0b00
    TWO   = 0b01
    THREE = 0b10
    ZERO  = 0b11


    def cycles(self) -> int:
        return (self.value + 1) % len(ReadDelay)


class RxNibble(IntEnum, shape = 2):
    NONE      = 0b00
    HIGH      = 0b01
    LOW       = 0b10
    LOW_AHEAD = 0b11


class QspiState(StrEnum):
    BUS_RELEASED = "BUS_RELEASED"

    IDLE       = "IDLE"
    CLOSE      = "CLOSE"
    CMD        = "CMD"
    ADDR       = "ADDR"
    WAIT       = "WAIT"
    READ_DATA  = "READ_DATA"
    LOOKAHEAD  = "LOOKAHEAD"
    WRITE_DATA = "WRITE_DATA"


QSPI_STATE_CODES: dict = {
    QspiState.BUS_RELEASED: 0,
    QspiState.IDLE:         1,
    QspiState.CLOSE:        2,
    QspiState.CMD:          3,
    QspiState.ADDR:         4,
    QspiState.WAIT:         5,
    QspiState.READ_DATA:    6,
    QspiState.LOOKAHEAD:    7,
    QspiState.WRITE_DATA:   8
}

QSPI_STATE_BITS: int = (len(QSPI_STATE_CODES) - 1).bit_length()

DRIVING_STATES: frozenset = frozenset((QspiState.CMD, QspiState.ADDR, QspiState.WRITE_DATA))

CMD_PERIODS: int = 2
ADDR_PERIODS: int = 6
BYTE_PERIODS: int = 2
WAIT_PERIODS: int = 4
# The APS6404L PSRAM has an undocumented behavior forQPI Fast Read where bursts that starts at an
# odd address returns each even-addressed byte after the first from two addresses earlier. So a read
# from an odd address starts at the even address below it, and then discards that byte pass in WAIT.
SKIP_PERIODS: int = BYTE_PERIODS

MAX_PERIODS: int = max(CMD_PERIODS, ADDR_PERIODS, BYTE_PERIODS, WAIT_PERIODS + SKIP_PERIODS)
READ_FRAME_PERIODS: int = CMD_PERIODS + ADDR_PERIODS + WAIT_PERIODS + SKIP_PERIODS + BYTE_PERIODS

PAGE_BITS: int = 10

# tCEM is 8 us for the standard grade APS6404L. The tcem counter counts SCK periods of two clocks,
# so a preset of P periods holds chip select low for at most tCEM at clocks of at least 2P / tCEM.
TCEM_NS: int = 8_000
CLOCKS_PER_SCK: int = 2
TCEM_PRESETS: tuple = (20, 48, 100, 200)
TCEM_MIN_CLOCKS_HZ: tuple = tuple(
    (periods * CLOCKS_PER_SCK * 1_000_000_000 + TCEM_NS - 1) // TCEM_NS for periods in TCEM_PRESETS
)
TCEM_PRESET_BITS: int = 2
TCEM_MARGIN: int = 4

MAX_READ_DELAY: int = max(delay.cycles() for delay in ReadDelay)

LOOK_BYTES: int = 2

SD_OE_QUAD: int = 0b1111
SD_OE_NONE: int = 0b0000


class QspiController(Component):

    # MisaCore connections
    mem_addr: In(16)
    mem_write_data: In(8)
    mem_write_enable: In(1)
    mem_request: In(1)
    mem_fetch: In(1)

    mem_ready: Out(1)
    mem_read_data: Out(8)
    mem_mapped: Out(1)
    mem_caps: Out(3)

    # Memory device connections
    sck: Out(1)
    cs_n: Out(3)
    sd_o: Out(4)
    sd_oe: Out(4)
    sd_i: In(4)

    # Host/top connections
    bus_granted: In(1)
    device_select: In(ChipSelect)
    read_delay: In(ReadDelay)
    tcem_preset: In(TCEM_PRESET_BITS)
    bus_claim: Out(1)

    state_data: Out(QSPI_STATE_BITS)


    def __init__(self, tcem_presets: tuple = TCEM_PRESETS):
        if (len(tcem_presets) != 1 << TCEM_PRESET_BITS):
            raise ValueError(
                f"tcem_presets has {len(tcem_presets)} entries, where the {TCEM_PRESET_BITS} bit "
                f"tcem_preset input selects one of {1 << TCEM_PRESET_BITS}"
            )
        for periods in tcem_presets:
            if (periods < READ_FRAME_PERIODS + TCEM_MARGIN):
                raise ValueError(
                    f"the tCEM preset of {periods} periods cannot hold the {READ_FRAME_PERIODS} "
                    f"period read frame plus the {TCEM_MARGIN} period margin"
                )
        self.tcem_presets: tuple = tuple(tcem_presets)
        super().__init__()


    def elaborate(self, platform: object) -> Module:
        m: Module = Module()

        self.elaborate_clocking(m)
        self.elaborate_datapath(m)
        self.elaborate_pins(m)
        self.elaborate_serve(m)
        self.elaborate_receive(m)

        states: list = [
            (QspiState.BUS_RELEASED, self.elaborate_bus_released),
            (QspiState.IDLE,         self.elaborate_idle),
            (QspiState.CLOSE,        self.elaborate_close),
            (QspiState.CMD,          self.elaborate_cmd),
            (QspiState.ADDR,         self.elaborate_addr),
            (QspiState.WAIT,         self.elaborate_wait),
            (QspiState.READ_DATA,    self.elaborate_read_data),
            (QspiState.LOOKAHEAD,    self.elaborate_lookahead),
            (QspiState.WRITE_DATA,   self.elaborate_write_data)
        ]

        with m.FSM(init = QspiState.BUS_RELEASED) as fsm:
            fsm.encoding.update(QSPI_STATE_CODES)
            for state, elaborator in states:
                with m.State(state):
                    elaborator(m)

        assert fsm.encoding.keys() == QSPI_STATE_CODES.keys(), \
            "QspiController: QSPI_STATE_CODES does not enumerate every state of the FSM"
        m.d.comb += self.state_data.eq(fsm.state)

        return m


    def elaborate_clocking(self, m: Module) -> None:
        self.phase: Signal = Signal(1)
        self.tick: Signal = Signal(1)
        self.clocking: Signal = Signal(1)
        self.sck_high: Signal = Signal(1)

        m.d.sync += self.phase.eq(~self.phase)
        m.d.comb += self.tick.eq(self.phase)

        m.d.sync += self.sck_high.eq(~self.phase & self.clocking)
        m.d.comb += self.sck.eq(self.sck_high)


    def elaborate_datapath(self, m: Module) -> None:
        self.out_nibble: Signal = Signal(4)
        self.shift_in: Signal = Signal(8)
        self.count: Signal = Signal(range(MAX_PERIODS + 1))
        self.cs_assert: Signal = Signal(1)
        self.writing: Signal = Signal(1)
        self.claimed: Signal = Signal(1)
        self.driving: Signal = Signal(1)

        self.burst_open: Signal = Signal(1)
        self.burst_prefetchable: Signal = Signal(1)
        self.burst_next: Signal = Signal(16)
        self.tcem: Signal = Signal(range(max(self.tcem_presets) + 1))
        self.tcem_cutoff: Signal = Signal(range(max(self.tcem_presets) + 1))

        self.look_count: Signal = Signal(range(LOOK_BYTES + 1))
        self.look_addr: Signal = Signal(16)
        self.look_head: Signal = Signal(8)
        self.look_tail: Signal = Signal(8)
        self.look_clear: Signal = Signal(1)
        self.serve_look: Signal = Signal(1)

        self.rx_strobe: Signal = Signal(RxNibble)
        self.delivered: Signal = Signal(RxNibble)
        self.rx_busy: Signal = Signal(1)

        m.d.comb += [
            self.mem_mapped.eq(1),
            self.mem_caps.eq(AccessKind.EXECUTE | AccessKind.WRITE | AccessKind.READ),
            self.bus_claim.eq(self.claimed),
            self.sd_oe.eq(Mux(self.driving, SD_OE_QUAD, SD_OE_NONE))
        ]

        self.elaborate_requests(m)
        self.elaborate_tcem(m)


    def elaborate_requests(self, m: Module) -> None:
        self.read_request: Signal = Signal(1)
        self.write_request: Signal = Signal(1)
        self.prefetchable: Signal = Signal(1)
        self.at_burst_next: Signal = Signal(1)
        self.hit_look: Signal = Signal(1)
        self.write_hits_look: Signal = Signal(1)
        self.taking_head: Signal = Signal(1)
        self.hit_burst: Signal = Signal(1)
        self.tcem_ok: Signal = Signal(1)
        self.pair_room: Signal = Signal(1)
        self.burst_resumable: Signal = Signal(1)
        self.burst_extendable: Signal = Signal(1)
        self.clearing: Signal = Signal(1)

        m.d.comb += [
            self.read_request.eq(self.mem_request & ~self.mem_write_enable),
            self.write_request.eq(self.mem_request & self.mem_write_enable),
            self.prefetchable.eq(self.mem_fetch | in_vector_table(self.mem_addr)),
            self.at_burst_next.eq(self.burst_next == self.mem_addr),
            self.hit_look.eq((self.look_count != 0) & (self.look_addr == self.mem_addr)),
            self.write_hits_look.eq(
                self.hit_look
                | ((self.look_count == LOOK_BYTES) & (self.look_addr + 1 == self.mem_addr))
            ),
            self.taking_head.eq(
                self.serve_look | (self.read_request & self.hit_look & self.bus_granted)
            ),
            self.tcem_ok.eq(self.tcem < self.tcem_cutoff),
            self.pair_room.eq(self.tcem + BYTE_PERIODS < self.tcem_cutoff),

            # An even byte is read only with room for the odd byte after it, so that a burst
            # never pauses or closes with an odd byte next.
            self.burst_resumable.eq(
                self.burst_open & Mux(self.burst_next[0], self.tcem_ok, self.pair_room)
            ),
            self.hit_burst.eq(self.burst_resumable & self.at_burst_next),

            self.burst_extendable.eq(
                Mux(self.burst_next[0], self.pair_room, self.tcem_ok)
                & (self.burst_next[0:PAGE_BITS] != (1 << PAGE_BITS) - 1)
            ),

            # The waiting request will empty the buffer. Data reads leave memory, and so the
            # buffer, as they are.
            self.clearing.eq(
                (self.read_request & ~self.hit_look & ~self.at_burst_next & self.prefetchable)
                | (self.write_request & self.write_hits_look)
            )
        ]

        with m.If(self.taking_head & ~self.serve_look):
            m.d.sync += self.serve_look.eq(1)

        with m.If(self.mem_ready & self.read_request):
            m.d.sync += self.burst_prefetchable.eq(self.prefetchable)

        with m.Switch(self.tcem_preset):
            for index, periods in enumerate(self.tcem_presets):
                with m.Case(index):
                    m.d.comb += self.tcem_cutoff.eq(periods - TCEM_MARGIN)


    def elaborate_tcem(self, m: Module) -> None:
        with m.If(~self.cs_assert):
            m.d.sync += self.tcem.eq(0)
        with m.Elif(self.tick & self.tcem_ok):
            m.d.sync += self.tcem.eq(self.tcem + 1)


    def elaborate_pins(self, m: Module) -> None:
        for index in range(len(ChipSelect)):
            m.d.comb += self.cs_n[index].eq(~(self.cs_assert & (self.device_select == index)))

        m.d.comb += self.sd_o.eq(self.out_nibble)


    def elaborate_serve(self, m: Module) -> None:
        with m.If(self.serve_look):
            m.d.comb += [self.mem_read_data.eq(self.look_head), self.mem_ready.eq(1)]
            m.d.sync += self.serve_look.eq(0)

        pushing: Value = self.delivered == RxNibble.LOW_AHEAD
        with m.If(self.look_clear):
            m.d.sync += self.look_count.eq(0)
        with m.Elif(pushing & self.serve_look):
            m.d.sync += [
                self.look_head.eq(Mux(self.look_count == 1, self.shift_in, self.look_tail)),
                self.look_tail.eq(self.shift_in),
                self.look_addr.eq(self.look_addr + 1)
            ]
        with m.Elif(pushing):
            m.d.sync += self.look_count.eq(self.look_count + 1)
            with m.If(self.look_count == 0):
                m.d.sync += [self.look_head.eq(self.shift_in), self.look_addr.eq(self.burst_next)]
            with m.Else():
                m.d.sync += self.look_tail.eq(self.shift_in)
        with m.Elif(self.serve_look):
            m.d.sync += [
                self.look_count.eq(self.look_count - 1),
                self.look_head.eq(self.look_tail),
                self.look_addr.eq(self.look_addr + 1)
            ]


    def elaborate_receive(self, m: Module) -> None:
        stages: list = [self.rx_strobe]
        for index in range(MAX_READ_DELAY):
            stage: Signal = Signal(RxNibble, name = f"rx_stage_{index + 1}")
            m.d.sync += stage.eq(stages[-1])
            stages.append(stage)

        taken: Signal = Signal(RxNibble)
        with m.Switch(self.read_delay):
            for delay in ReadDelay:
                with m.Case(delay):
                    arriving: list = [
                        stage != RxNibble.NONE for stage in stages[1:delay.cycles() + 1]
                    ]
                    m.d.comb += [
                        taken.eq(stages[delay.cycles()]),
                        self.rx_busy.eq(Cat(self.delivered != RxNibble.NONE, *arriving).any())
                    ]

        with m.If(taken != RxNibble.NONE):
            m.d.sync += self.shift_in.eq(Cat(self.sd_i, self.shift_in[0:4]))
        with m.If((taken == RxNibble.LOW) | (taken == RxNibble.LOW_AHEAD)):
            m.d.sync += self.delivered.eq(taken)
        with m.Else():
            m.d.sync += self.delivered.eq(RxNibble.NONE)

        with m.Switch(self.delivered):
            with m.Case(RxNibble.LOW):
                m.d.comb += [self.mem_read_data.eq(self.shift_in), self.mem_ready.eq(1)]
                m.d.sync += self.burst_next.eq(self.burst_next + 1)
            with m.Case(RxNibble.LOW_AHEAD):
                with m.If(self.read_request & self.at_burst_next & (self.look_count == 0)
                          & ~self.serve_look):
                    m.d.sync += self.serve_look.eq(1)
                m.d.sync += self.burst_next.eq(self.burst_next + 1)


    def count_period(self, m: Module) -> Value:
        done: Signal = Signal(1)
        with m.If(self.tick):
            m.d.sync += self.count.eq(self.count - 1)
            with m.If(self.count == 1):
                m.d.comb += done.eq(1)
        return done


    def drive_quad(self, m: Module, value: Value, following: Value = None) -> Value:
        upcoming: Value = value.word_select((self.count - 2).as_unsigned(), 4)
        m.d.comb += self.clocking.eq(1)
        with m.If(self.tick):
            with m.If(self.count != 1):
                m.d.sync += self.out_nibble.eq(upcoming)
            if (following is not None):
                with m.Else():
                    m.d.sync += self.out_nibble.eq(following)
        return self.count_period(m)


    def shift_in_quad(self, m: Module, low: RxNibble) -> Value:
        m.d.comb += self.clocking.eq(1)
        with m.If(~self.tick & (self.count == 1)):
            m.d.comb += self.rx_strobe.eq(low)
        with m.Elif(~self.tick):
            m.d.comb += self.rx_strobe.eq(RxNibble.HIGH)
        return self.count_period(m)


    def goto(self, m: Module, state: QspiState) -> None:
        m.next = state
        m.d.sync += [
            self.claimed.eq(state != QspiState.BUS_RELEASED),
            self.driving.eq(state in DRIVING_STATES)
        ]


    def start_frame(self, m: Module, opcode: QspiCmd) -> None:
        with m.If(self.burst_open):
            self.close_burst(m)
        with m.Else():
            m.d.sync += [
                self.out_nibble.eq(C(opcode, 8)[4:8]),
                self.count.eq(CMD_PERIODS),
                self.cs_assert.eq(1),
                self.writing.eq(opcode == QspiCmd.WRITE)
            ]
            self.goto(m, QspiState.CMD)


    def close_burst(self, m: Module) -> None:
        m.d.sync += [self.cs_assert.eq(0), self.burst_open.eq(0)]
        self.goto(m, QspiState.CLOSE)


    def start_lookahead(self, m: Module) -> None:
        m.d.sync += self.count.eq(BYTE_PERIODS)
        self.goto(m, QspiState.LOOKAHEAD)


    def elaborate_bus_released(self, m: Module) -> None:
        m.d.comb += self.look_clear.eq(1)
        with m.If(self.bus_granted):
            self.goto(m, QspiState.IDLE)


    def elaborate_idle(self, m: Module) -> None:
        # The head leaves the buffer before the next byte arrives, so the next read may start
        # while the core takes it
        room: Value = self.look_count == Mux(self.burst_next[0], LOOK_BYTES, LOOK_BYTES - 1)
        with m.If(self.rx_busy):
            pass
        with m.Elif(self.taking_head):
            with m.If(self.tick & self.bus_granted & self.burst_resumable & self.prefetchable
                      & room):
                self.start_lookahead(m)
        with m.Elif(~self.bus_granted):
            with m.If(self.burst_open):
                self.close_burst(m)
            with m.Else():
                self.goto(m, QspiState.BUS_RELEASED)
        with m.Elif(~self.tick):
            pass
        with m.Elif(self.write_request):
            m.d.comb += self.look_clear.eq(self.write_hits_look)
            self.start_frame(m, QspiCmd.WRITE)
        with m.Elif(self.read_request & self.hit_burst):
            m.d.comb += self.look_clear.eq(1)
            m.d.sync += self.count.eq(BYTE_PERIODS)
            self.goto(m, QspiState.READ_DATA)
        with m.Elif(self.read_request):
            m.d.comb += self.look_clear.eq(self.prefetchable)
            self.start_frame(m, QspiCmd.FAST_READ)
        with m.Elif(self.burst_open & ~(self.burst_resumable & self.burst_prefetchable)):
            self.close_burst(m)
        with m.Elif(self.burst_resumable & (self.look_count == 0)):
            self.start_lookahead(m)


    def elaborate_close(self, m: Module) -> None:
        with m.If(self.tick):
            self.goto(m, QspiState.IDLE)


    def elaborate_cmd(self, m: Module) -> None:
        opcode: Value = Mux(self.writing, C(QspiCmd.WRITE, 8), C(QspiCmd.FAST_READ, 8))
        with m.If(self.drive_quad(m, opcode, following = C(0, 4))):
            m.d.sync += [
                self.count.eq(ADDR_PERIODS),
                self.burst_next.eq(self.mem_addr)
            ]
            self.goto(m, QspiState.ADDR)


    def elaborate_addr(self, m: Module) -> None:
        odd_read: Value = ~self.writing & self.mem_addr[0]
        address: Value = Cat(self.mem_addr[0] & ~odd_read, self.mem_addr[1:], C(0, 8))
        with m.If(self.drive_quad(m, address, self.mem_write_data[4:8])):
            with m.If(self.writing):
                m.d.sync += self.count.eq(BYTE_PERIODS)
                self.goto(m, QspiState.WRITE_DATA)
            with m.Else():
                m.d.sync += self.count.eq(WAIT_PERIODS + Mux(odd_read, SKIP_PERIODS, 0))
                self.goto(m, QspiState.WAIT)


    def elaborate_wait(self, m: Module) -> None:
        m.d.comb += self.clocking.eq(1)
        with m.If(self.count_period(m)):
            m.d.sync += self.count.eq(BYTE_PERIODS)
            self.goto(m, QspiState.READ_DATA)


    def elaborate_read_data(self, m: Module) -> None:
        with m.If(self.shift_in_quad(m, RxNibble.LOW)):
            with m.If(self.burst_extendable & self.prefetchable):
                m.d.sync += [self.burst_open.eq(1), self.count.eq(BYTE_PERIODS)]
                self.goto(m, QspiState.LOOKAHEAD)
            with m.Else():
                self.close_burst(m)


    def elaborate_lookahead(self, m: Module) -> None:
        # After an even byte, its partner follows unless the buffer might not hold it or the
        # waiting request would clear the buffer anyway.
        partner_room: Value = (self.look_count == 0) | ((self.look_count == 1) & self.taking_head)
        with m.If(self.shift_in_quad(m, RxNibble.LOW_AHEAD)):
            with m.If(~self.burst_next[0] & partner_room & ~self.clearing):
                m.d.sync += self.count.eq(BYTE_PERIODS)
            with m.Elif(self.burst_extendable):
                self.goto(m, QspiState.IDLE)
            with m.Else():
                self.close_burst(m)


    def elaborate_write_data(self, m: Module) -> None:
        with m.If(self.drive_quad(m, self.mem_write_data)):
            m.d.comb += self.mem_ready.eq(1)
            m.d.sync += self.writing.eq(0)
            self.close_burst(m)
