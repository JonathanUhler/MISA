from array import array

from misa.board import Board
from misa.constants import (
    PAGE_BITS, TCEM_NS, UIO_CS, UIO_SD, ChipSelect, InputPin, QspiCmd, QspiDelayPeriods, UioPin
)
from misa.psram import MEMORY_SIZE, NIBBLE_BITS, read_image
from misa.uiobus import SCK_MASK, SD_MASK, UIO_PINS_TO_NIBBLE, uio_nibble_to_pins


class PmodError(Exception):
    pass


class Lanes:
    SERIAL = 1
    QUAD   = 4


FIELD_BITS: int = max(UIO_SD) - UIO_SD[0] + 1
FIELD_MASK: int = (1 << FIELD_BITS) - 1
FIELDS_PER_WORD: int = 6
WORD_BITS: int = FIELDS_PER_WORD * FIELD_BITS
WORD_SHIFT: int = 32 - WORD_BITS
NIBBLE_FIELDS: bytes = bytes(
    [uio_nibble_to_pins(nibble) >> UIO_SD[0] for nibble in range(1 << NIBBLE_BITS)]
)
BYTE_FIELDS: array = array("H", [
    (NIBBLE_FIELDS[byte >> NIBBLE_BITS] << FIELD_BITS) | NIBBLE_FIELDS[byte & 0xF]
    for byte in range(256)
])
RELEASE_FIELD: int = SCK_MASK >> UIO_SD[0]
DRIVE_FIELD: int = (SD_MASK | SCK_MASK) >> UIO_SD[0]

COMMAND_BITS: int = QspiDelayPeriods.CMD * NIBBLE_BITS
ADDRESS_BITS: int = QspiDelayPeriods.ADDR * NIBBLE_BITS
ADDRESS_BYTES: int = QspiDelayPeriods.ADDR // QspiDelayPeriods.BYTE
SERIAL_SHIFT: int = 32 - COMMAND_BITS

PAGE_SIZE: int = 1 << PAGE_BITS
FIFO_WORDS: int = 4
SET_LIMIT: int = 31
CYCLES_PER_SCK: int = 2
CYCLES_PER_SCK_IN: int = 3
FRAME_OVERHEAD_CYCLES: int = 4


def frame_cycles(n_out: int, n_in: int) -> int:
    return CYCLES_PER_SCK * n_out + CYCLES_PER_SCK_IN * n_in + FRAME_OVERHEAD_CYCLES


def reply_words(lanes: int, n_in: int) -> int:
    return (n_in // FIELDS_PER_WORD + 1) if (lanes == Lanes.QUAD) else 1


def quad_words(head: bytes, data: object = b"", tail: tuple = ()) -> array:
    words: array = array("I")
    value: int = 0
    fields: int = 0
    for part in (head, data):
        for byte in part:
            value = (value << (2 * FIELD_BITS)) | BYTE_FIELDS[byte]
            fields += 2
            if (fields == FIELDS_PER_WORD):
                words.append(value)
                value = 0
                fields = 0
    for field in tail:
        value = (value << FIELD_BITS) | field
        fields += 1
        if (fields == FIELDS_PER_WORD):
            words.append(value)
            value = 0
            fields = 0
    if (fields > 0):
        words.append(value << ((FIELDS_PER_WORD - fields) * FIELD_BITS))
    return words


def quad_samples(words: array, count: int) -> bytearray:
    nibbles: bytearray = bytearray(count)
    full_words: int = count // FIELDS_PER_WORD
    for index in range(count):
        word: int = index // FIELDS_PER_WORD
        fields: int = FIELDS_PER_WORD if (word < full_words) else count % FIELDS_PER_WORD
        shift: int = FIELD_BITS * (fields - 1 - index % FIELDS_PER_WORD)
        nibbles[index] = UIO_PINS_TO_NIBBLE[((words[word] >> shift) & FIELD_MASK) << UIO_SD[0]]
    return nibbles


def frame_spans(address: int, count: int, frame_bytes: int) -> object:
    if (address < 0 or count < 0 or address + count > MEMORY_SIZE):
        raise PmodError(
            f"{count} bytes at {hex(address)} do not fit in the {MEMORY_SIZE}-byte address space"
        )
    offset: int = 0
    while (offset < count):
        target: int = address + offset
        size: int = min(frame_bytes, count - offset, PAGE_SIZE - target % PAGE_SIZE)
        yield offset, size
        offset += size


class PsramPmod:

    DEFAULT_SCK_HZ: int = 10_000_000
    # The fastest PIO QSPI clock that Tiny Tapeout's own Pmod flash scripts use on these pins.
    MAX_SCK_HZ: int = 16_000_000
    FRAME_BYTES: int = 8
    PSRAM_CHIPS: tuple = (ChipSelect.RAM_A, ChipSelect.RAM_B)
    # APS6404L Read ID responds with a manufacturer byte and then a known good die byte (Table 4)
    ID_BITS: int = 16
    KGD_PASS: int = 0x5D
    KGD_FAIL: int = 0x55
    READ_ID_PERIODS: int = COMMAND_BITS + ADDRESS_BITS


    def __init__(self, board: Board, device_select: int, sck_hz: int = DEFAULT_SCK_HZ,
                 engine: object = None) -> None:
        chip: int = ChipSelect.from_device_select(device_select)
        if (chip not in self.PSRAM_CHIPS):
            raise PmodError(
                f"device_select {device_select} addresses the flash, which PsramPmod does not use"
            )
        if (not 0 < sck_hz <= self.MAX_SCK_HZ):
            raise PmodError(f"sck_hz must be between 1 and {self.MAX_SCK_HZ}, not {sck_hz}")
        if (engine is None):
            from misa.pio import QspiEngine
            engine = QspiEngine(sck_hz)
        self.board: Board = board
        self.device_select: int = device_select
        self.cs_pin: int = UIO_CS[chip]
        self.uio_mask: int = SD_MASK | SCK_MASK | (1 << self.cs_pin)
        self.engine: object = engine
        self.lanes: int = None
        self.max_cycles: int = TCEM_NS * engine.sys_hz // (engine.divider * 1_000_000_000)
        self._check_tcem(self.READ_ID_PERIODS, self.ID_BITS)


    def _check_tcem(self, n_out: int, n_in: int) -> None:
        cycles: int = frame_cycles(n_out, n_in)
        if (cycles > self.max_cycles):
            raise PmodError(
                f"a frame of {n_out + n_in} SCK periods at {self.engine.sck_hz} Hz would "
                f"hold CS low for longer than tCEM ({TCEM_NS} ns), so raise sck_hz"
            )


    def __enter__(self) -> object:
        self.open()
        return self


    def __exit__(self, exc_type: object, exc_value: object, traceback: object) -> None:
        self.close()


    def open(self) -> None:
        self.board.lend_uio(self.uio_mask)
        self.lanes = None
        try:
            self.engine.start()
        except BaseException:
            self.board.release_uio()
            raise


    def close(self) -> None:
        self.lanes = None
        try:
            self.engine.stop()
        finally:
            self.board.release_uio()


    def _frame(self, lanes: int, words: array, shift: int, n_out: int, n_in: int) -> array:
        if (self.board.uio_lent != self.uio_mask):
            raise PmodError("the uio pins are not lent to this PsramPmod, so open() it first")
        replies: int = reply_words(lanes, n_in)
        if (len(words) > FIFO_WORDS or replies > FIFO_WORDS or not 0 < n_out <= SET_LIMIT + 1
            or n_in > SET_LIMIT):
            raise PmodError(
                f"a frame of {len(words)} words, {n_out} periods out and {n_in} in does "
                "not fit the PIO FIFOs and counters"
            )
        self._check_tcem(n_out, n_in)
        if (lanes != self.lanes):
            self.engine.select(lanes, self.cs_pin)
            self.lanes = lanes
        reply: array = array("I", [0] * replies)
        self.engine.frame(words, shift, n_out, n_in, reply)
        return reply


    def _command(self, lanes: int, command: int) -> None:
        if (lanes == Lanes.QUAD):
            self._frame(lanes, quad_words(bytes((command,))), WORD_SHIFT, QspiDelayPeriods.CMD, 0)
        else:
            self._frame(lanes, array("I", [command]), SERIAL_SHIFT, COMMAND_BITS, 0)


    def reset(self) -> None:
        # A device left in QPI mode takes the quad pair. One in SPI mode sees two clocks of a
        # command and ignores it when CS rises, then takes the serial pair, which is the reset
        # that the datasheet requires after power-up. Python leaves far more than tRST (50 ns)
        # before the next command.
        for lanes in (Lanes.QUAD, Lanes.SERIAL):
            self._command(lanes, QspiCmd.RESET_ENABLE)
            self._command(lanes, QspiCmd.RESET)


    def read_id(self) -> (int, int):
        reply: array = self._frame(
            Lanes.SERIAL,
            array("I", [QspiCmd.READ_ID]),
            SERIAL_SHIFT,
            self.READ_ID_PERIODS,
            self.ID_BITS
        )
        return reply[0] >> 8, reply[0] & 0xFF


    def enter_quad(self) -> None:
        self._command(Lanes.SERIAL, QspiCmd.ENTER_QUAD)


    def init(self) -> None:
        self.reset()
        manufacturer, known_good_die = self.read_id()
        if (known_good_die != self.KGD_PASS):
            raise PmodError(self.describe_id(manufacturer, known_good_die))
        self.enter_quad()


    def describe_id(self, manufacturer: int, known_good_die: int) -> str:
        where: str = UioPin.name(self.cs_pin)
        if (manufacturer == 0xFF and known_good_die == 0xFF):
            return (
                f"nothing answered Read ID on {where}, as SD1 stayed high (is the Pmod plugged in?)"
            )
        if (known_good_die == self.KGD_FAIL):
            return (
                f"the PSRAM on {where} reports a failed die (known good die {hex(known_good_die)})"
            )
        return (
            f"the PSRAM on {where} answered Read ID with manufacturer {hex(manufacturer)} and "
            f"known good die {hex(known_good_die)}, where {hex(self.KGD_PASS)} means a good die"
        )


    def write(self, address: int, data: object) -> None:
        view: memoryview = memoryview(data)
        for offset, size in frame_spans(address, len(data), self.FRAME_BYTES):
            head: bytes = \
                bytes((QspiCmd.WRITE,)) + (address + offset).to_bytes(ADDRESS_BYTES, "big")
            words: array = quad_words(head, view[offset:offset + size])
            n_out: int = QspiDelayPeriods.CMD + QspiDelayPeriods.ADDR + QspiDelayPeriods.BYTE * size
            self._frame(Lanes.QUAD, words, WORD_SHIFT, n_out, 0)


    # The APS6404L PSRAM has an undocumented behavior for QPI Fast Read from an odd address, where
    # it returns wrong data after its first byte. So, as in the memory controller, a read from an
    # odd address starts at the byte below it and drops that byte. FRAME_BYTES is even, so every
    # frame starts even.
    def read(self, address: int, count: int) -> bytearray:
        skip: int = address % 2
        start: int = address - skip
        data: bytearray = bytearray(skip + count)
        for offset, size in frame_spans(start, skip + count, self.FRAME_BYTES):
            head: bytes = \
                bytes((QspiCmd.FAST_READ,)) + (start + offset).to_bytes(ADDRESS_BYTES, "big")
            words: array = quad_words(head, tail = (RELEASE_FIELD, DRIVE_FIELD))
            n_in: int = QspiDelayPeriods.WAIT + QspiDelayPeriods.BYTE * size
            reply: array = self._frame(
                Lanes.QUAD, words, WORD_SHIFT, QspiDelayPeriods.CMD + QspiDelayPeriods.ADDR, n_in
            )
            nibbles: bytearray = quad_samples(reply, n_in)
            for index in range(size):
                first: int = QspiDelayPeriods.WAIT + QspiDelayPeriods.BYTE * index
                data[offset + index] = (nibbles[first] << NIBBLE_BITS) | nibbles[first + 1]
        return data[skip:]


    def verify(self, address: int, data: object) -> None:
        view: memoryview = memoryview(data)
        for offset in range(0, len(data), PAGE_SIZE):
            expected: bytes = bytes(view[offset:offset + PAGE_SIZE])
            actual: bytearray = self.read(address + offset, len(expected))
            if (actual != expected):
                index: int = next(i for i in range(len(expected)) if actual[i] != expected[i])
                raise PmodError(
                    f"{hex(address + offset + index)} reads back {hex(actual[index])} "
                    f"instead of {hex(expected[index])}"
                )


    def load(self, path: str, verify: bool = True) -> None:
        image: bytearray = bytearray(MEMORY_SIZE)
        read_image(path, image)
        self.write(0, image)
        if (verify):
            self.verify(0, image)


    @classmethod
    def probe(cls, board: Board, sck_hz: int = DEFAULT_SCK_HZ, engine: object = None) -> dict:
        found: dict = {}
        for device_select in range(1 << InputPin.DEVICE_SELECT_WIDTH):
            chip: int = ChipSelect.from_device_select(device_select)
            if (chip in cls.PSRAM_CHIPS and chip not in found):
                with cls(board, device_select, sck_hz, engine) as psram:
                    psram.reset()
                    found[chip] = psram.read_id()
        return found
