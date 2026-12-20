from dataclasses import dataclass
import gc
from random import Random
from typing import ClassVar

from amaranth.sim import Simulator
from pytest import mark, raises

from misa_hw.qspi_controller import (
    MAX_READ_DELAY, READ_FRAME_PERIODS, TCEM_MARGIN, TCEM_PRESETS, ChipSelect, QspiController,
    ReadDelay
)

from memory import MEMORY_SIZE
from pmod import PSRAM_PAGE_SIZE, PmodBus, PmodDevice, Transaction, read_span
from programs import RESET_VECTOR, VECTOR_TABLE_LO


DEVICES: dict = {
    ChipSelect.RAM_A: PmodDevice.RAM_A,
    ChipSelect.RAM_B: PmodDevice.RAM_B,
    ChipSelect.FLASH: PmodDevice.FLASH
}

MIN_TCEM_PERIODS: int = READ_FRAME_PERIODS + TCEM_MARGIN
TCEM_PRESET_INDICES: tuple = tuple(range(len(TCEM_PRESETS)))
DEFAULT_TCEM_PRESET: int = TCEM_PRESETS.index(48)

ROUND_TRIPS: tuple = tuple(range(MAX_READ_DELAY + 1))

PREFETCH_GAP: int = 8
LONG_IDLE: int = 120

RANDOM_SCRIPT_LENGTH: int = 160


@dataclass(frozen = True)
class Request:
    addr: int
    write: bool = False
    data: int = 0x00
    gap: int = 0
    fetch: bool = False


@dataclass(frozen = True)
class Release:
    hold: int = 8
    pokes: tuple = ()
    device: ChipSelect = None
    pending: Request = None


@dataclass(frozen = True)
class Served:
    request: Request
    device: PmodDevice
    data: int
    raised: int
    ready: int
    early: bool = False


class QspiBench:

    CLAIM_LIMIT: ClassVar[int] = 256
    REQUEST_LIMIT: ClassVar[int] = 1024


    def __init__(self, images: dict = None, tcem_preset: int = DEFAULT_TCEM_PRESET,
                 read_delay: ReadDelay = ReadDelay.ONE, round_trip: int = 0,
                 device: ChipSelect = ChipSelect.RAM_A, seed: int = 0) -> None:
        self.controller: QspiController = QspiController()
        self.pmod: PmodBus = PmodBus.with_images(images or {}, seed = seed,
                                                 max_select = 2 * TCEM_PRESETS[tcem_preset],
                                                 round_trip = round_trip)
        self.tcem_preset: int = tcem_preset
        self.read_delay: ReadDelay = read_delay
        self.device: ChipSelect = device
        self.granted: bool = True
        self.served: list = []
        self.cycle: int = 0


    def run(self, script: tuple) -> list:
        simulator: Simulator = Simulator(self.controller)
        simulator.add_clock(1e-6)

        async def bench(ctx: object) -> None:
            ctx.set(self.controller.tcem_preset, self.tcem_preset)
            ctx.set(self.controller.read_delay, self.read_delay)
            for item in script:
                if (isinstance(item, Request)):
                    await self._request(ctx, item)
                else:
                    await self._release(ctx, item)

        simulator.add_testbench(bench)
        simulator.run()
        return self.served


    async def _request(self, ctx: object, request: Request, raised: int = None) -> None:
        if (raised is None):
            for _ in range(request.gap):
                await self._cycle(ctx, None)
            raised = self.cycle

        while (True):
            device: PmodDevice = DEVICES[self.device]
            ready, data = await self._cycle(ctx, request)
            if (ready):
                self.served.append(Served(request, device, data, raised, self.cycle))
                return
            assert self.cycle - raised < self.REQUEST_LIMIT, (
                f"the request {request} has waited {self.REQUEST_LIMIT} cycles with the bus "
                f"{'granted' if (self.granted) else 'released'}"
            )


    async def _release(self, ctx: object, release: Release) -> None:
        self.granted = False
        revoked: int = self.cycle
        pending: Request = release.pending
        while (ctx.get(self.controller.bus_claim)):
            device: PmodDevice = DEVICES[self.device]
            ready, data = await self._cycle(ctx, pending)
            if (ready):
                self.served.append(Served(pending, device, data, revoked, self.cycle, early = True))
                pending = None
            assert self.cycle - revoked < self.CLAIM_LIMIT, (
                f"bus_claim is still high {self.CLAIM_LIMIT} cycles after the grant was withdrawn"
            )

        assert not self.pmod.busy(), "bus_claim fell while a transaction was still open"
        for device, addr, value in release.pokes:
            self.pmod.devices[device].poke(addr, value)
        for _ in range(release.hold):
            ready, _ = await self._cycle(ctx, pending)
            assert not ready, "a request was served while the host owned the bus"
            assert not ctx.get(self.controller.bus_claim), \
                "bus_claim rose again while bus_granted was low"

        if (release.device is not None):
            self.device = release.device
        self.granted = True
        if (pending is not None):
            await self._request(ctx, pending, raised = revoked)


    def _raise(self, ctx: object, request: Request) -> None:
        controller: QspiController = self.controller
        ctx.set(controller.mem_request, int(request is not None))
        if (request is not None):
            ctx.set(controller.mem_addr, request.addr)
            ctx.set(controller.mem_write_enable, int(request.write))
            ctx.set(controller.mem_write_data, request.data)
            ctx.set(controller.mem_fetch, int(request.fetch))


    def _response(self, ctx: object) -> tuple:
        ready: int = ctx.get(self.controller.mem_ready)
        return (ready, ctx.get(self.controller.mem_read_data) if (ready) else None)


    def _decoy(self, request: Request) -> Request:
        if (request is None):
            return Request(self.cycle % MEMORY_SIZE)
        if (self.cycle % 2):
            return None
        return Request(request.addr ^ 0xFFFF, not request.write, request.data ^ 0xFF,
                       fetch = not request.fetch)


    async def _cycle(self, ctx: object, request: Request) -> tuple:
        controller: QspiController = self.controller
        ctx.set(controller.bus_granted, int(self.granted))
        ctx.set(controller.device_select, self.device)

        self._raise(ctx, self._decoy(request))
        decoyed: tuple = self._response(ctx)
        self._raise(ctx, request)
        assert self._response(ctx) == decoyed, (
            f"cycle {self.cycle}: mem_ready and mem_read_data changed with the request alone, so "
            f"the controller answers a request in the same cycle it is raised"
        )

        cs_n: int = ctx.get(controller.cs_n)
        if (ctx.get(controller.bus_claim)):
            lines: dict = {device: (cs_n >> select) & 1 for select, device in DEVICES.items()}
            sd_in: int = self.pmod.step(lines, ctx.get(controller.sck), ctx.get(controller.sd_o),
                                        ctx.get(controller.sd_oe))
        else:
            assert cs_n == (1 << len(ChipSelect)) - 1, (
                f"cycle {self.cycle}: bus_claim is low while chip selects {cs_n:#05b} are "
                "asserted, so the top tri-states a select in the middle of a transaction"
            )
            sd_in = self.pmod.step({device: 1 for device in PmodDevice}, 0, 0, 0)
        ctx.set(controller.sd_i, sd_in)

        ready: int = ctx.get(controller.mem_ready)
        data: int = ctx.get(controller.mem_read_data)
        assert (not ready) or (request is not None), \
            f"cycle {self.cycle}: mem_ready rose with no request raised"

        self.cycle += 1
        await ctx.tick()
        return (ready, data)


def images(seed: int = 0) -> dict:
    rng: Random = Random(seed)
    return {device: rng.randbytes(MEMORY_SIZE) for device in PmodDevice}


def reads(transactions: list) -> list:
    return [entry for entry in transactions if (not entry.write)]


def covering(transactions: list, addr: int) -> Transaction:
    for entry in transactions:
        if (entry.address <= addr < entry.address + len(entry.data)):
            return entry
    return None


@mark.parametrize("addr", [0x0000, 0x0001, 0x03FF, 0x0400, 0x7FFF, 0xC000, 0xFFFE, 0xFFFF])
def test_a_read_returns_the_byte_the_ram_holds(addr: int) -> None:
    held: dict = images()
    served: list = QspiBench(held).run((Request(addr),))
    assert served[0].data == held[PmodDevice.RAM_A][addr]


@mark.parametrize("addr", [0x0000, 0x03FF, 0x0400, 0xFFFF])
def test_a_write_lands_in_the_ram_and_reads_back(addr: int) -> None:
    held: dict = images()
    value: int = held[PmodDevice.RAM_A][addr] ^ 0xA5
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((Request(addr, write = True, data = value), Request(addr)))

    assert bench.pmod.devices[PmodDevice.RAM_A].memory[addr] == value
    assert served[1].data == value


def test_sequential_fetches_continue_one_burst() -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run(tuple(Request(0x0100 + offset, fetch = True) for offset in range(8)))

    assert [entry.data for entry in served] == list(held[PmodDevice.RAM_A][0x0100:0x0108])
    frames: list = reads(bench.pmod.transactions())
    assert len(frames) == 1, (
        f"eight sequential fetches took {len(frames)} frames, where a burst inside one page and "
        f"well under tCEM can serve them all with one command and address"
    )


def test_a_burst_is_closed_at_every_page_boundary() -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    first: int = PSRAM_PAGE_SIZE - 6
    served: list = bench.run(tuple(Request(first + offset, fetch = True) for offset in range(12)))

    assert [entry.data for entry in served] == list(held[PmodDevice.RAM_A][first:first + 12])
    opening: Transaction = covering(reads(bench.pmod.transactions()), first)
    assert opening.address + len(opening.data) == PSRAM_PAGE_SIZE, (
        f"the burst from {first:#06x} ended after {len(opening.data)} bytes rather than at the "
        f"page boundary {PSRAM_PAGE_SIZE:#06x}"
    )


def round_trips_for(delay: ReadDelay) -> tuple:
    return tuple(trip for trip in (delay.cycles() - 1, delay.cycles()) if (trip >= 0))


@mark.parametrize("read_delay", (ReadDelay.ZERO, ReadDelay.THREE),
                  ids = lambda delay: f"delay{delay.cycles()}")
@mark.parametrize("tcem_preset", TCEM_PRESET_INDICES,
                  ids = lambda index: f"tcem{TCEM_PRESETS[index]}")
def test_chip_select_never_outlasts_tcem(tcem_preset: int, read_delay: ReadDelay) -> None:
    held: dict = images()
    script: list = []
    for offset in range(240):
        script.append(Request(0x2000 + offset, gap = offset % 7, fetch = True))
        if (offset % 60 == 59):
            script.append(Request(0x2000 + offset + 1, gap = LONG_IDLE, fetch = True))

    bench: QspiBench = QspiBench(held, tcem_preset = tcem_preset, read_delay = read_delay,
                                 round_trip = read_delay.cycles())
    served: list = bench.run(tuple(script))
    periods: int = TCEM_PRESETS[tcem_preset]

    assert [entry.data for entry in served] == [held[PmodDevice.RAM_A][request.addr]
                                                for request in script]
    assert bench.pmod.longest_select <= 2 * periods
    if (periods > MIN_TCEM_PERIODS):
        assert max(len(entry.data) for entry in bench.pmod.transactions()) > 1, \
            "no burst ever served a second byte, so the tCEM limit was never approached"


def window_script() -> tuple:
    sequential: tuple = tuple(Request(0x0300 + offset, gap = offset % 3, fetch = True)
                              for offset in range(12))
    return sequential + (
        Request(0x7FFE, fetch = True), Request(PSRAM_PAGE_SIZE - 2, fetch = True),
        Request(PSRAM_PAGE_SIZE - 1, fetch = True), Request(PSRAM_PAGE_SIZE, fetch = True),
        Request(0x0300, gap = PREFETCH_GAP, fetch = True), Request(0x5A5A),
        Request(0x5A5B, gap = PREFETCH_GAP)
    )


@mark.parametrize("round_trip", ROUND_TRIPS, ids = lambda cycles: f"trip{cycles}")
@mark.parametrize("read_delay", list(ReadDelay), ids = lambda delay: f"delay{delay.cycles()}")
def test_each_read_delay_reads_correctly_only_inside_its_window(read_delay: ReadDelay,
                                                                round_trip: int) -> None:
    held: dict = images()
    script: tuple = window_script()
    served: list = QspiBench(held, read_delay = read_delay, round_trip = round_trip).run(script)

    correct: list = [entry.data == held[PmodDevice.RAM_A][entry.request.addr] for entry in served]
    if (round_trip in round_trips_for(read_delay)):
        assert all(correct), (
            f"a read delay of {read_delay.cycles()} cycles returned the wrong byte for "
            f"{correct.count(False)} of {len(correct)} reads across a {round_trip} cycle round "
            f"trip, which it should cover"
        )
    else:
        assert correct.count(True) < len(correct) // 2, (
            f"a read delay of {read_delay.cycles()} cycles returned {correct.count(True)} of "
            f"{len(correct)} bytes correctly across a {round_trip} cycle round trip, which it "
            f"should sample outside of"
        )


@mark.parametrize("presets, problem", [
    (TCEM_PRESETS[:-1], "selects one of 4"),
    ((MIN_TCEM_PERIODS - 1, 48, 100, 200), f"cannot hold the {READ_FRAME_PERIODS} period read")
], ids = ["three-presets", "too-short"])
@mark.filterwarnings("ignore::amaranth.hdl.UnusedElaboratable")
def test_the_controller_refuses_a_tcem_table_it_cannot_honour(presets: tuple,
                                                              problem: str) -> None:
    with raises(ValueError, match = problem):
        QspiController(presets)
    gc.collect()


# A fetch from an odd address buffers the even byte after it and that byte's partner, so the two
# later cases store over the head and the tail of a full buffer.
@mark.parametrize("first, target", [(0x1234, 0x1235), (0x1233, 0x1234), (0x1233, 0x1235)],
                  ids = ("only", "head", "tail"))
def test_a_write_replaces_a_prefetched_byte(first: int, target: int) -> None:
    held: dict = images()
    value: int = held[PmodDevice.RAM_A][target] ^ 0xFF
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((
        Request(first, fetch = True),
        Request(target, write = True, data = value, gap = PREFETCH_GAP),
        *(Request(addr, fetch = True) for addr in range(first + 1, target + 1))
    ))

    prefetch: Transaction = covering(reads(bench.pmod.transactions()), target)
    assert prefetch is not None, f"{target:#06x} was never prefetched after the fetch of {first:#06x}"
    assert [entry.data for entry in served[2:]] == \
        list(held[PmodDevice.RAM_A][first + 1:target]) + [value]


@mark.parametrize("between, kept", [
    (Request(0x3000, gap = PREFETCH_GAP), True),
    (Request(0x3000, write = True, data = 0x5A, gap = PREFETCH_GAP), True),
    (Request(0x3000, gap = PREFETCH_GAP, fetch = True), False)
], ids = ("data-read", "write-elsewhere", "fetch-elsewhere"))
def test_only_a_fetch_elsewhere_drops_the_prefetched_bytes(between: Request, kept: bool) -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((Request(0x0600, fetch = True), between, Request(0x0601, fetch = True)))

    assert served[2].data == held[PmodDevice.RAM_A][0x0601]
    frames: list = [entry for entry in reads(bench.pmod.transactions())
                    if (entry.address <= 0x0601 < entry.address + len(entry.data))]
    assert len(frames) == (1 if (kept) else 2), (
        f"0x0601 was read in {len(frames)} frames around a {between}, where the prefetched byte "
        f"should {'stay buffered' if (kept) else 'be dropped and read again'}"
    )


@mark.parametrize("read_delay", (ReadDelay.ZERO, ReadDelay.ONE, ReadDelay.THREE),
                  ids = lambda delay: f"delay{delay.cycles()}")
@mark.parametrize("tcem_preset", TCEM_PRESET_INDICES,
                  ids = lambda index: f"tcem{TCEM_PRESETS[index]}")
def test_a_fetch_stream_reads_each_byte_once(tcem_preset: int, read_delay: ReadDelay) -> None:
    held: dict = images()
    script: tuple = tuple(Request(0x2000 + offset, gap = (0, 1, 3, 0, 6, 2)[offset % 6], fetch = True)
                          for offset in range(200))
    bench: QspiBench = QspiBench(held, tcem_preset = tcem_preset, read_delay = read_delay,
                                 round_trip = read_delay.cycles())
    served: list = bench.run(script)

    assert [entry.data for entry in served] == list(held[PmodDevice.RAM_A][0x2000:0x2000 + 200])
    frames: list = reads(bench.pmod.transactions())
    twice: list = [later.describe() for earlier, later in zip(frames, frames[1:])
                   if (later.address < earlier.address + len(earlier.data))]
    assert not twice, (
        f"a sequential fetch stream read bytes again in {twice}, so a burst restarted at an odd "
        f"byte or a prefetched byte was dropped"
    )


@mark.parametrize("addr, fetch, prefetched", [
    (0x0100, True, True),
    (0x0101, True, True),
    (0x0100, False, False),
    (0x8010, False, False),
    (VECTOR_TABLE_LO - 1, False, False),
    (VECTOR_TABLE_LO, False, True),
    (RESET_VECTOR, False, True)
], ids = lambda value: str(value) if (isinstance(value, bool)) else f"{value:#06x}")
def test_only_a_fetch_or_a_vector_table_read_prefetches(addr: int, fetch: bool,
                                                        prefetched: bool) -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((Request(addr, fetch = fetch), Request(0x3000, gap = LONG_IDLE)))

    assert served[0].data == held[PmodDevice.RAM_A][addr]
    frame: Transaction = covering(reads(bench.pmod.transactions()), addr)
    assert (frame.address, len(frame.data)) == \
        read_span(addr, (2 + addr % 2) if (prefetched) else 1), (
        f"a {'fetch' if (fetch) else 'data read'} at {addr:#06x} was sent as {frame.describe()}, "
        f"where it should {'prefetch the next byte, and its partner if it is even' if (prefetched) else 'read only its own'}"
    )


def test_each_data_read_is_its_own_single_byte_frame() -> None:
    held: dict = images()
    first: int = 0x8010
    script: tuple = tuple(Request(first + offset, gap = gap)
                          for offset, gap in enumerate((0, 0, 1, PREFETCH_GAP, 5, 0)))
    bench: QspiBench = QspiBench(held)
    served: list = bench.run(script)

    assert [entry.data for entry in served] == \
        list(held[PmodDevice.RAM_A][first:first + len(script)])
    frames: list = [(entry.address, len(entry.data)) for entry in reads(bench.pmod.transactions())]
    assert frames == [read_span(request.addr, 1) for request in script], (
        f"sequential data reads were sent as the frames {frames}, where each should read no "
        f"further than its own byte"
    )


@mark.parametrize("gap", (0, PREFETCH_GAP), ids = ("in-flight", "buffered"))
def test_a_data_read_of_a_prefetched_byte_reads_no_further(gap: int) -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((
        Request(0x0600, fetch = True), Request(0x0601, gap = gap),
        Request(0x3000, gap = LONG_IDLE)
    ))

    assert served[1].data == held[PmodDevice.RAM_A][0x0601]
    assert covering(reads(bench.pmod.transactions()), 0x0602) is None, (
        "a data read served from the prefetched byte made the controller read the byte after it"
    )


def test_the_burst_closes_before_the_bus_is_let_go() -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((
        Request(0x0040, fetch = True), Release(hold = 10), Request(0x0041, fetch = True)
    ))

    assert served[1].data == held[PmodDevice.RAM_A][0x0041]
    assert len(reads(bench.pmod.transactions())) == 2, \
        "the burst was continued after the host had owned the bus"


def test_the_host_can_rewrite_memory_while_it_holds_the_bus() -> None:
    held: dict = images()
    target: int = 0x0041
    value: int = held[PmodDevice.RAM_A][target] ^ 0x5A
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((
        Request(target - 1, fetch = True), Request(target - 1, gap = PREFETCH_GAP, fetch = True),
        Release(pokes = ((PmodDevice.RAM_A, target, value),)), Request(target)
    ))

    assert covering(reads(bench.pmod.transactions()), target) is not None, \
        "the byte the host rewrites was never prefetched, so a stale copy was never possible"
    assert served[2].data == value


def test_a_request_waits_while_the_bus_is_released() -> None:
    held: dict = images()
    hold: int = 40
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((Request(0x0100), Release(hold = hold, pending = Request(0x3000))))

    assert served[1].data == held[PmodDevice.RAM_A][0x3000]
    assert served[1].ready - served[1].raised > hold


@mark.parametrize("select", list(ChipSelect), ids = lambda select: select.name)
def test_device_select_addresses_one_chip(select: ChipSelect) -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held, device = select)
    served: list = bench.run((Request(0x4321), Request(0x8000)))

    assert [entry.data for entry in served] == \
        [held[DEVICES[select]][0x4321], held[DEVICES[select]][0x8000]]
    touched: set = {entry.device for entry in bench.pmod.transactions()}
    assert touched == {DEVICES[select]}


def test_a_write_to_the_flash_is_dropped() -> None:
    held: dict = images()
    old: int = held[PmodDevice.FLASH][0x0200]
    bench: QspiBench = QspiBench(held, device = ChipSelect.FLASH)
    served: list = bench.run((Request(0x0200, write = True, data = old ^ 0xFF), Request(0x0200)))

    assert served[1].data == old
    assert bench.pmod.devices[PmodDevice.FLASH].memory[0x0200] == old


def test_switching_chips_while_released_forgets_the_prefetch() -> None:
    held: dict = images()
    bench: QspiBench = QspiBench(held)
    served: list = bench.run((
        Request(0x0500, fetch = True), Request(0x0500, gap = PREFETCH_GAP, fetch = True),
        Release(device = ChipSelect.RAM_B), Request(0x0501)
    ))

    assert served[2].device == PmodDevice.RAM_B
    assert served[2].data == held[PmodDevice.RAM_B][0x0501]


def random_script(rng: Random) -> tuple:
    script: list = []
    addr: int = rng.randrange(MEMORY_SIZE)
    for _ in range(RANDOM_SCRIPT_LENGTH):
        roll: float = rng.random()
        gap: int = rng.choice((0, 0, 0, 1, 2, 5, PREFETCH_GAP, 30))
        if (roll < 0.55):
            addr = (addr + 1) % MEMORY_SIZE
            script.append(Request(addr, gap = gap, fetch = rng.random() < 0.7))
        elif (roll < 0.70):
            edge: int = rng.randrange(MEMORY_SIZE // PSRAM_PAGE_SIZE) * PSRAM_PAGE_SIZE - 2
            addr = rng.choice((rng.randrange(MEMORY_SIZE), edge % MEMORY_SIZE))
            script.append(Request(addr, gap = gap, fetch = rng.random() < 0.5))
        elif (roll < 0.92):
            near: int = (addr + rng.randint(-2, 3)) % MEMORY_SIZE
            script.append(Request(near, write = True, data = rng.getrandbits(8), gap = gap))
        else:
            pokes: tuple = tuple(
                (rng.choice(list(PmodDevice)), (addr + rng.randint(-1, 2)) % MEMORY_SIZE,
                 rng.getrandbits(8))
                for _ in range(rng.randint(0, 3))
            )
            device: ChipSelect = rng.choice((None, None, *ChipSelect))
            pending: Request = rng.choice(
                (None, Request((addr + 1) % MEMORY_SIZE, fetch = rng.random() < 0.5))
            )
            script.append(Release(rng.randint(1, 12), pokes, device, pending))
    return tuple(script)


def check_stream(script: tuple, served: list, held: dict, label: str) -> None:
    shadow: dict = {device: bytearray(image) for device, image in held.items()}
    device: PmodDevice = PmodDevice.RAM_A
    index: int = 0

    def access(request: Request) -> None:
        nonlocal index
        entry: Served = served[index]
        assert (entry.request, entry.device) == (request, device), \
            (f"access {index} served {entry.request} on {entry.device}, "
             "expected {request} on {device}")
        if (not request.write):
            assert entry.data == shadow[device][request.addr], (
                f"access {index} ({request}) on {device} returned {entry.data:#04x} where the "
                f"shadow memory holds {shadow[device][request.addr]:#04x} ({label})"
            )
        elif (device != PmodDevice.FLASH):
            shadow[device][request.addr] = request.data
        index += 1

    for item in script:
        if (isinstance(item, Request)):
            access(item)
            continue
        early: bool = (item.pending is not None) and served[index].early
        if (early):
            access(item.pending)
        for poked, addr, value in item.pokes:
            shadow[poked][addr] = value
        if (item.device is not None):
            device = DEVICES[item.device]
        if (item.pending is not None) and (not early):
            access(item.pending)

    assert index == len(served), f"{len(served) - index} accesses were served that nobody raised"


@mark.random
def test_a_random_access_stream_matches_a_shadow_memory(campaign_seed: int) -> None:
    rng: Random = Random(campaign_seed)
    held: dict = images(campaign_seed)
    script: tuple = random_script(rng)
    tcem_preset: int = rng.choice(TCEM_PRESET_INDICES)
    read_delay: ReadDelay = rng.choice(list(ReadDelay))
    round_trip: int = rng.choice(round_trips_for(read_delay))

    served: list = QspiBench(held, tcem_preset = tcem_preset, read_delay = read_delay,
                             round_trip = round_trip, seed = campaign_seed).run(script)
    check_stream(script, served, held, f"seed {campaign_seed}, tcem {TCEM_PRESETS[tcem_preset]}, "
                                       f"delay {read_delay.cycles()}, trip {round_trip}")
