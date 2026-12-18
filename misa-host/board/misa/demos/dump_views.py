import sys

sys.path.append("../../")

from misa.board import Board, BoardError


def run(name: str, tt: object = None) -> None:
    board: Board = Board.connect(name, tt, pmod = False)
    try:
        board.boot()
        for i in range(64):  # With no memory, hardware reaches the first PC overflow in ~40 cycles
            board.step()
            for line in board.get_outputs():
                print(f"  i = {i}  |  {line}")
            print()
    finally:
        board.retire()
