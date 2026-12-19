from array import array

import rp2
from machine import Pin, freq
from time import ticks_diff, ticks_ms

from misa.board import Board
from misa.constants import UIO_SD, UioPin
from misa.pmod import CYCLES_PER_SCK, WORD_BITS, Lanes, PmodError


# Frame lengths are set with these, encoded for the one side-set bit (SCK) that every instruction of
# both programs carries.
SET_X: int = rp2.asm_pio_encode("set(x, 0)", 1)
SET_Y: int = rp2.asm_pio_encode("set(y, 0)", 1)


# Before each frame the host sets Y to the SCK periods out minus one and X to the periods in, fills
# the TX FIFO, and starts the state machine, so CS falls only once the whole frame is queued. Each
# frame ends by pushing a word after CS rises. Each SCK period in falls, samples as SCK rises (data
# leaves the memory on the falling edge), and only then loops, so CS rises right after the last
# sample, before SCK falls again, and the memory never starts on the byte after it. The asm_pio
# decorator hides the module's globals while it assembles a program, so the bodies use literal bit
# counts.
@rp2.asm_pio(
    out_init = (rp2.PIO.OUT_LOW, rp2.PIO.IN_LOW, rp2.PIO.OUT_LOW, rp2.PIO.IN_LOW, rp2.PIO.IN_LOW),
    set_init = rp2.PIO.OUT_HIGH,
    sideset_init = rp2.PIO.OUT_LOW
)
def serial_frame() -> None:
    wrap_target()
    pull(block)                 .side(0)
    set(pins, 0)                .side(0)
    label("out_loop")
    out(pins, 1)                .side(0)
    jmp(y_dec, "out_loop")      .side(1)
    jmp(not_x, "frame_end")     .side(1)
    jmp(x_dec, "in_loop")       .side(1)
    label("in_loop")
    nop()                       .side(0)
    in_(pins, 1)                .side(1)
    jmp(x_dec, "in_loop")       .side(1)
    label("frame_end")
    set(pins, 1)                .side(1)
    push(block)                 .side(0)
    wrap()


# Reads release SD (and drive it again once CS is high) with two OUT PINDIRS fields that follow the
# command and address in the TX FIFO.
@rp2.asm_pio(
    out_init = (rp2.PIO.OUT_LOW,) * 5,
    set_init = rp2.PIO.OUT_HIGH,
    sideset_init = rp2.PIO.OUT_LOW,
    autopull = True,
    pull_thresh = WORD_BITS,
    autopush = True,
    push_thresh = WORD_BITS
)
def quad_frame() -> None:
    wrap_target()
    pull(block)                 .side(0)
    set(pins, 0)                .side(0)
    label("out_loop")
    out(pins, 5)                .side(0)
    jmp(y_dec, "out_loop")      .side(1)
    jmp(not_x, "frame_end")     .side(1)
    out(pindirs, 5)             .side(1)
    jmp(x_dec, "in_loop")       .side(1)
    label("in_loop")
    nop()                       .side(0)
    in_(pins, 5)                .side(1)
    jmp(x_dec, "in_loop")       .side(1)
    set(pins, 1)                .side(1)
    out(pindirs, 5)             .side(1)
    label("frame_end")
    set(pins, 1)                .side(1)
    push(block)                 .side(0)
    wrap()


class QspiEngine:

    PIO_INDEX: int = 2
    STATE_MACHINE: int = 0
    GPIO_BASE: int = 16
    PROGRAMS: dict = {Lanes.SERIAL: serial_frame, Lanes.QUAD: quad_frame}
    IN_PINS: dict = {Lanes.SERIAL: UIO_SD[1], Lanes.QUAD: UIO_SD[0]}
    TIMEOUT_MS: int = 10


    def __init__(self, sck_hz: int) -> None:
        self.sys_hz: int = freq()
        self.divider: int = -(-self.sys_hz // (CYCLES_PER_SCK * sck_hz))
        self.sck_hz: int = self.sys_hz // (self.divider * CYCLES_PER_SCK)
        self.pio: object = rp2.PIO(self.PIO_INDEX)
        self.sm: object = None
        self.loaded: list = []


    def gpio(self, uio_pin: int) -> Pin:
        return Pin(Board.UIO_GPIO_BASE + uio_pin)


    def start(self) -> None:
        if (self.pio.gpio_base() != Pin(self.GPIO_BASE)):
            try:
                self.pio.gpio_base(self.GPIO_BASE)
            except OSError:
                raise PmodError(f"PIO {self.PIO_INDEX} already holds programs, so its GPIO base "
                                f"cannot move to GPIO {self.GPIO_BASE}")


    def stop(self) -> None:
        if (self.sm is not None):
            self.sm.active(0)
        self.sm = None
        for lanes in self.loaded:
            self.pio.remove_program(self.PROGRAMS[lanes])
        self.loaded = []


    def select(self, lanes: int, cs_pin: int) -> None:
        self.sm = self.pio.state_machine(
            self.STATE_MACHINE,
            self.PROGRAMS[lanes],
            freq = self.sys_hz // self.divider,
            in_base = self.gpio(self.IN_PINS[lanes]),
            out_base = self.gpio(UIO_SD[0]),
            set_base = self.gpio(cs_pin),
            sideset_base = self.gpio(UioPin.SCK)
        )
        if (lanes not in self.loaded):
            self.loaded.append(lanes)


    def frame(self, words: array, shift: int, n_out: int, n_in: int, replies: array) -> None:
        sm: object = self.sm
        sm.exec(SET_Y | (n_out - 1))
        sm.exec(SET_X | n_in)
        sm.put(words, shift)
        sm.active(1)
        start: int = ticks_ms()
        while (sm.rx_fifo() < len(replies)):
            if (ticks_diff(ticks_ms(), start) > self.TIMEOUT_MS):
                sm.active(0)
                raise PmodError(f"the PIO did not finish a frame within {self.TIMEOUT_MS} ms")
        sm.active(0)
        sm.get(replies)
