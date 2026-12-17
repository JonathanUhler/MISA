import sys

sys.path.append("../../")

from misa.board import Board, BoardError, decode_pads, decode_view
from misa.constants import UI_BUS_GRANTED, VIEW_NAMES


def run(name: str, tt: object = None) -> None:
    board: Board = Board.connect(name, tt)
    try:
        board.check_inputs()
        board.reset()
        board.set_ui_in(1 << UI_BUS_GRANTED)
        board.set_rst(0)
        for i in range(38):  # With no memory, hardware reaches the first PC overflow in 38 cycles
            board.step()
            views: bytearray = board.sample()
            for view in range(len(VIEW_NAMES)):
                print(f"  i = {i}  |  {VIEW_NAMES[view]:>13}:  {decode_view(view, views[view])}")
            print(f"  i = {i}  |  {'PADS':>13}:  {decode_pads(views[-1])}")
            print()
    finally:
        board.park()
