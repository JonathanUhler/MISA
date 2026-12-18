import sys

sys.path.append("../../")

from misa.board import Board, BoardError
from misa.constants import VIEW_NAMES, decode_pads, decode_view


def run(name: str, tt: object = None) -> None:
    board: Board = Board.connect(name, tt)
    try:
        board.boot()
        for i in range(41):  # With no memory, hardware reaches the first PC overflow in 41 cycles
            board.step()
            views: bytearray = board.sample()
            for view in range(len(VIEW_NAMES)):
                print(f"  i = {i}  |  {VIEW_NAMES[view]:>13}:  {decode_view(view, views[view])}")
            print(f"  i = {i}  |  {'PADS':>13}:  {decode_pads(views[-1])}")
            print()
    finally:
        board.retire()
