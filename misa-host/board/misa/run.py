from misa.board import Board
from misa.constants import ViewField, decode_field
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
    state: str = decode_field(ViewField.CORE_STATE, board.get_core_state())
    print(f"{state} after {cycles} cycles in {elapsed} ms ({rate} cycles/s), "
          f"{memory.frames} memory frames")
    print(f"PC={hex(board.get_pc())} CAUSE={hex(board.get_cause())} "
          f"FAULT={hex(board.get_fault())}")
    return cycles


def run(name: str, path: str, tt: object = None, **options: object) -> None:
    board: Board = Board.connect(name, tt, pmod = False)
    try:
        run_image(board, path, **options)
    finally:
        board.retire()
