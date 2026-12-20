from misa.board import Board
from misa.constants import CLOCK_HZ, CoreState, SettingsPin, TcemPreset, ViewField, decode_field
from misa.pmod import PsramPmod
from misa.psram import PsramModel

try:
    from time import ticks_diff, ticks_ms
except ImportError:
    from time import monotonic

    def ticks_ms() -> int:
        return int(monotonic() * 1000)

    def ticks_diff(end: int, start: int) -> int:
        return end - start


CYCLE_LIMIT: int = 1_000_000
TIME_LIMIT_MS: int = 10_000


def report(board: Board, summary: str) -> None:
    state: str = decode_field(ViewField.CORE_STATE, board.get_core_state())
    print(f"{state} after {summary}")
    print(f"PC={hex(board.get_pc())} CAUSE={hex(board.get_cause())} "
          f"FAULT={hex(board.get_fault())}")


def fastest_tcem_preset(hz: int) -> int:
    fastest: int = TcemPreset.CLK_FREQ_4_5
    for preset in range(1 << SettingsPin.TCEM_PRESET_WIDTH):
        if (TcemPreset.min_clock_hz(preset) <= hz):
            fastest = preset
    return fastest


def run_image(board: Board, path: str, limit: int = CYCLE_LIMIT, interrupts: tuple = (),
              device_select: int = 0, read_delay: int = 0, tcem_preset: int = 0) -> int:
    memory: PsramModel = PsramModel(device_select, read_delay, tcem_preset)
    memory.load(path)
    board.boot(
        device_select = memory.device_select,
        read_delay = memory.read_delay,
        tcem_preset = memory.tcem_preset
    )
    start: int = ticks_ms()
    cycles: int = board.run(memory, limit, interrupts)
    elapsed: int = ticks_diff(ticks_ms(), start)

    rate: int = (cycles * 1000 // elapsed) if (elapsed > 0) else 0
    report(
        board, f"{cycles} cycles in {elapsed} ms ({rate} cycles/s), {memory.frames} memory frames"
    )
    return cycles


def run_pmod(board: Board, path: str, limit_ms: int = TIME_LIMIT_MS, device_select: int = 0,
             read_delay: int = 0, tcem_preset: int = None, hz: int = CLOCK_HZ,
             sck_hz: int = PsramPmod.DEFAULT_SCK_HZ, verify: bool = True) -> int:
    preset: int = fastest_tcem_preset(hz) if (tcem_preset is None) else tcem_preset
    board._check_clock(hz, preset)
    board.retire()
    print(f"loading image to the Pmod PSRAM (this can take up to 20 seconds)...")
    start: int = ticks_ms()
    with PsramPmod(board, device_select, sck_hz) as psram:
        psram.init()
        psram.load(path, verify)
    loaded: int = ticks_diff(ticks_ms(), start)
    print(f"image loaded after {loaded} ms")

    board.boot(
        device_select = device_select,
        read_delay = read_delay,
        tcem_preset = preset,
        hz = hz
    )
    start = ticks_ms()
    while (board.get_core_state() != CoreState.HALTED and ticks_diff(ticks_ms(), start) < limit_ms):
        pass
    elapsed: int = ticks_diff(ticks_ms(), start)
    board.freeze()

    report(
        board, f"{elapsed} ms at {hz} Hz with tcem_preset={preset}"
    )
    return elapsed


def run(name: str, path: str, tt: object = None, pmod: bool = False, **options: object) -> None:
    board: Board = Board.connect(name, tt, pmod = pmod)
    try:
        if (pmod):
            run_pmod(board, path, **options)
        else:
            run_image(board, path, **options)
    finally:
        board.retire()
