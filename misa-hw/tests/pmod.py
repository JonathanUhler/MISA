from collections import deque
from dataclasses import dataclass, field
from enum import IntEnum, StrEnum
from random import Random
from typing import ClassVar

from memory import MEMORY_SIZE


ALL_LINES: int = 0b1111
NIBBLE_BITS: int = 4
COMMAND_NIBBLES: int = 2
ADDRESS_NIBBLES: int = 6
BYTE_NIBBLES: int = 2
PSRAM_PAGE_SIZE: int = 1024


class PmodError(AssertionError):
    ...


class PmodDevice(StrEnum):
    FLASH = "flash"
    RAM_A = "RAM A"
    RAM_B = "RAM B"


class QpiCommand(IntEnum):
    WRITE          = 0x02
    FAST_READ      = 0x0B
    QUAD_WRITE     = 0x38
    FAST_READ_QUAD = 0xEB


# The frame the controller sends for a read of count bytes from address, which starts at the even
# address at or below it.
def read_span(address: int, count: int) -> tuple:
    return (address & ~1, count + address % 2)


class Phase(StrEnum):
    IDLE    = "idle"
    COMMAND = "command"
    ADDRESS = "address"
    WAIT    = "wait"
    READ    = "read"
    WRITE   = "write"


@dataclass
class Transaction:

    device: PmodDevice
    start: int
    command: int = None
    address: int = None
    write: bool = False
    data: bytearray = field(default_factory = bytearray)
    end: int = None
    aborted: bool = False


    def describe(self) -> str:
        command: str = "no command" if (self.command is None) else f"command {self.command:#04x}"
        address: str = "" if (self.address is None) else f" at {self.address:#06x}"
        return f"{self.device} {command}{address} ({len(self.data)} bytes, cycles " \
               f"{self.start}-{self.end})"


class QpiDevice:

    def __init__(self, name: PmodDevice, contents: bytes, reads: dict, writes: tuple,
                 writable: bool, page_size: int = None, even_reads: tuple = ()) -> None:
        if (len(contents) != MEMORY_SIZE):
            raise ValueError(f"{name} holds {len(contents)} bytes, expected {MEMORY_SIZE}")
        self.name: PmodDevice = name
        self.memory: bytearray = bytearray(contents)
        self.reads: dict = dict(reads)
        self.writes: tuple = tuple(writes)
        self.writable: bool = writable
        self.page_size: int = page_size
        self.even_reads: tuple = tuple(even_reads)
        self.transactions: list = []
        self.written: int = 0
        self.current: Transaction = None
        self.phase: Phase = Phase.IDLE
        self.nibbles: list = []
        self.wait_left: int = 0
        self.offset: int = 0
        self.half: int = 0
        self.driving: bool = False
        self.out: int = 0
        self._snapshot: bytes = bytes(self.memory)
        self._snapshot_written: int = 0


    @classmethod
    def psram(cls, name: PmodDevice, contents: bytes) -> "QpiDevice":
        # APS6404L: Fast Read = 4 clocks and Fast Read Quad = 6 clocks. QPI write takes 02h or 38h.
        # A burst wraps inside its 1 KiB page, which a master must never read into. Measured on
        # the board, not in the datasheet: a Fast Read from an odd address returns each
        # even-addressed byte after the first from two addresses earlier.
        return cls(name, contents,
                   reads = {QpiCommand.FAST_READ: 4, QpiCommand.FAST_READ_QUAD: 6},
                   writes = (QpiCommand.WRITE, QpiCommand.QUAD_WRITE), writable = True,
                   page_size = PSRAM_PAGE_SIZE, even_reads = (QpiCommand.FAST_READ,))


    @classmethod
    def flash(cls, name: PmodDevice, contents: bytes) -> "QpiDevice":
        # W25Q128JV-DTR after Set Read Parameters (C0h) chose 4 dummy clocks. A Page Program
        # without Write Enable is ignored, so writes are accepted on the bus and dropped.
        return cls(name, contents, reads = {QpiCommand.FAST_READ: 4},
                   writes = (QpiCommand.WRITE,), writable = False)


    def snapshot(self) -> bytes:
        if (self.written != self._snapshot_written):
            self._snapshot = bytes(self.memory)
            self._snapshot_written = self.written
        return self._snapshot


    def poke(self, addr: int, value: int) -> None:
        if (self.current is not None):
            raise PmodError(f"{self.name} was written behind the bus while a transaction was open")
        self.memory[addr] = value
        self.written += 1


    def select(self, cycle: int) -> None:
        self.current = Transaction(self.name, cycle)
        self.phase = Phase.COMMAND
        self.nibbles = []
        self.wait_left = 0
        self.offset = 0
        self.half = 0
        self.driving = False


    def deselect(self, cycle: int) -> Transaction:
        transaction: Transaction = self.current
        transaction.end = cycle
        transaction.aborted = not (
            (self.phase in (Phase.READ, Phase.WRITE)) and (self.offset > 0)
            and (self.half == 0) and (not self.nibbles)
        )
        self.transactions.append(transaction)
        self.current = None
        self.phase = Phase.IDLE
        self.driving = False
        return transaction


    def rising(self, nibble: int, driven: int) -> None:
        if (self.phase in (Phase.COMMAND, Phase.ADDRESS, Phase.WRITE)):
            if (driven != ALL_LINES):
                raise PmodError(
                    f"{self.name} sampled the {self.phase} phase while the master drove only "
                    f"SD lines {driven:#06b}; the undriven lines are floating"
                )
            self.nibbles.append(nibble)
            self._advance()
        elif (self.phase == Phase.WAIT):
            self.wait_left -= 1
            if (self.wait_left == 0):
                self.phase = Phase.READ
        elif (self.phase == Phase.READ) and (self.driving):
            self._consume()


    def falling(self) -> None:
        if (self.phase == Phase.READ):
            byte: int = self.memory[self._address(self.offset)]
            self.out = (byte >> NIBBLE_BITS) if (self.half == 0) else (byte & ALL_LINES)
            self.driving = True


    def _advance(self) -> None:
        if (self.phase == Phase.COMMAND) and (len(self.nibbles) == COMMAND_NIBBLES):
            self._decode_command(self._join())
        elif (self.phase == Phase.ADDRESS) and (len(self.nibbles) == ADDRESS_NIBBLES):
            self._decode_address(self._join())
        elif (self.phase == Phase.WRITE) and (len(self.nibbles) == BYTE_NIBBLES):
            self._write(self._join())


    def _join(self) -> int:
        value: int = 0
        for nibble in self.nibbles:
            value = (value << NIBBLE_BITS) | nibble
        self.nibbles = []
        return value


    def _decode_command(self, command: int) -> None:
        self.current.command = command
        if (command in self.reads):
            self.wait_left = self.reads[command]
        elif (command in self.writes):
            self.current.write = True
        else:
            raise PmodError(f"{self.name} received command {command:#04x}, which it does not "
                            f"implement in QPI mode")
        self.phase = Phase.ADDRESS


    def _decode_address(self, address: int) -> None:
        if (address >= MEMORY_SIZE):
            raise PmodError(f"{self.name} was sent address {address:#08x}, outside the 64 KiB "
                            f"window that MISA addresses")
        if (address % 2) and (self.current.command in self.even_reads):
            raise PmodError(
                f"{self.name} was sent read command {self.current.command:#04x} at the odd "
                f"address {address:#06x}, from which it returns wrong data after the first byte"
            )
        self.current.address = address
        self.phase = Phase.WRITE if (self.current.write) else Phase.WAIT


    def _address(self, offset: int) -> int:
        start: int = self.current.address
        if (self.page_size is None):
            return (start + offset) % MEMORY_SIZE
        base: int = start - (start % self.page_size)
        return base + ((start % self.page_size) + offset) % self.page_size


    def _check_page(self, offset: int) -> None:
        if (self.page_size is None):
            if (self.current.address + offset >= MEMORY_SIZE):
                raise PmodError(f"{self.name} burst from {self.current.address:#06x} ran past the "
                                f"end of the 64 KiB window that MISA addresses")
            return
        if ((self.current.address % self.page_size) + offset >= self.page_size):
            raise PmodError(
                f"{self.name} burst from {self.current.address:#06x} reached byte {offset}, past "
                f"the end of its {self.page_size}-byte page, so the device wrapped to "
                f"{self._address(offset):#06x}; a burst must be closed at a page boundary"
            )


    def _consume(self) -> None:
        self.half += 1
        if (self.half < BYTE_NIBBLES):
            return
        self._check_page(self.offset)
        self.current.data.append(self.memory[self._address(self.offset)])
        self.offset += 1
        self.half = 0


    def _write(self, value: int) -> None:
        self._check_page(self.offset)
        self.current.data.append(value)
        if (self.writable):
            self.memory[self._address(self.offset)] = value
            self.written += 1
        self.offset += 1


class PmodBus:

    CS_PINS: ClassVar[dict] = {PmodDevice.FLASH: 0, PmodDevice.RAM_A: 6, PmodDevice.RAM_B: 7}
    SCK_PIN: ClassVar[int] = 3
    SD_PINS: ClassVar[tuple] = (1, 2, 4, 5)


    def __init__(self, devices: dict, max_select: int = None, min_deselect: int = 1,
                 allow_aborts: bool = False, round_trip: int = 0, seed: int = 0) -> None:
        if (set(devices) != set(PmodDevice)):
            raise ValueError(f"the Pmod carries {sorted(PmodDevice)}, not {sorted(devices)}")
        if (round_trip < 0):
            raise ValueError(f"a round trip of {round_trip} cycles would return a level early")
        self.devices: dict = dict(devices)
        self.max_select: int = max_select
        self.min_deselect: int = min_deselect
        self.allow_aborts: bool = allow_aborts
        self.random: Random = Random(seed)
        self.cycle: int = 0
        self.selected: PmodDevice = None
        self.select_cycles: int = 0
        self.deselect_cycles: int = min_deselect
        self.longest_select: int = 0
        self.last_sck: int = 0
        self.last_sd_out: int = 0
        self.last_sd_oe: int = 0
        self.returning: deque = deque([0] * round_trip)


    @classmethod
    def with_images(cls, images: dict, seed: int = 0, **options: object) -> "PmodBus":
        filler: Random = Random(seed)
        devices: dict = {}
        for name in PmodDevice:
            contents: bytes = images.get(name) or filler.randbytes(MEMORY_SIZE)
            devices[name] = QpiDevice.flash(name, contents) if (name == PmodDevice.FLASH) \
                else QpiDevice.psram(name, contents)
        return cls(devices, seed = seed, **options)


    def transactions(self, device: PmodDevice = None) -> list:
        names: tuple = tuple(PmodDevice) if (device is None) else (device,)
        merged: list = []
        for name in names:
            chip: QpiDevice = self.devices[name]
            merged.extend(chip.transactions)
            if (chip.current is not None):
                merged.append(chip.current)
        return sorted(merged, key = lambda entry: entry.start)


    def busy(self) -> bool:
        return self.selected is not None


    def step(self, cs_n: dict, sck: int, sd_out: int, sd_oe: int) -> int:
        low: list = [name for name in PmodDevice if (not cs_n[name])]
        if (len(low) > 1):
            raise PmodError(f"cycle {self.cycle}: {low} are selected together, and they share the "
                            f"data lines")
        selected: PmodDevice = low[0] if (low) else None

        if (selected != self.selected):
            if (self.selected is not None):
                self._finish(self.devices[self.selected])
            if (selected is not None):
                self._start(self.devices[selected], sck)
            self.selected = selected

        device: QpiDevice = None if (selected is None) else self.devices[selected]
        if (device is None):
            self.deselect_cycles += 1
        else:
            self._clock(device, sck, sd_out, sd_oe)

        level: int = (sd_out & sd_oe) | (self.random.getrandbits(NIBBLE_BITS) & ~sd_oe & ALL_LINES)
        if (device is not None) and (device.driving):
            if (sd_oe & ALL_LINES):
                raise PmodError(
                    f"cycle {self.cycle}: the master drives SD lines {sd_oe:#06b} while "
                    f"{device.name} drives read data onto them"
                )
            level = device.out

        self.last_sck = sck
        self.last_sd_out = sd_out
        self.last_sd_oe = sd_oe
        self.cycle += 1
        self.returning.append(level)
        return self.returning.popleft()


    def _start(self, device: QpiDevice, sck: int) -> None:
        if (sck):
            raise PmodError(f"cycle {self.cycle}: {device.name} was selected with SCK high; SPI "
                            f"mode 0 needs SCK low when CS falls")
        if (self.deselect_cycles < self.min_deselect):
            raise PmodError(
                f"cycle {self.cycle}: {device.name} was selected {self.deselect_cycles} cycles "
                f"after the last transaction ended, under the {self.min_deselect} cycle minimum "
                f"chip select high time"
            )
        device.select(self.cycle)
        self.select_cycles = 0


    def _finish(self, device: QpiDevice) -> None:
        transaction: Transaction = device.deselect(self.cycle)
        self.deselect_cycles = 0
        if (transaction.aborted) and (not self.allow_aborts):
            raise PmodError(f"{transaction.describe()} ended in the middle of a phase")


    def _clock(self, device: QpiDevice, sck: int, sd_out: int, sd_oe: int) -> None:
        if (sck) and (not self.last_sck):
            if ((sd_out ^ self.last_sd_out) & self.last_sd_oe) or (sd_oe != self.last_sd_oe):
                raise PmodError(
                    f"cycle {self.cycle}: the master changed the SD lines on the rising edge "
                    f"{device.name} samples them on"
                )
            device.rising(self.last_sd_out & ALL_LINES, self.last_sd_oe & ALL_LINES)
        elif (not sck) and (self.last_sck):
            # Winbond: "the IO pins should be high-impedance prior to the falling edge of the first
            # data out clock". A release on that same edge overlaps the device's drive.
            if (device.phase == Phase.READ) and (not device.driving) \
                    and (self.last_sd_oe & ALL_LINES):
                raise PmodError(
                    f"cycle {self.cycle}: the master drove SD lines {self.last_sd_oe:#06b} up to "
                    f"the falling edge on which {device.name} starts driving read data; it must "
                    f"release them before that edge"
                )
            device.falling()

        self.select_cycles += 1
        self.longest_select = max(self.longest_select, self.select_cycles)
        if (self.max_select is not None) and (self.select_cycles > self.max_select):
            raise PmodError(
                f"cycle {self.cycle}: {device.name} has been selected for {self.select_cycles} "
                f"cycles, over the {self.max_select} cycle limit that keeps CS low under tCEM"
            )
