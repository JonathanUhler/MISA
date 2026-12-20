from misa.constants import UIO_CS, ChipSelect, QspiCmd, TcemPreset
from misa.uiobus import CS_MASK, UIO_PINS_TO_NIBBLE, SCK_MASK


MEMORY_SIZE: int = 0x10000
NIBBLE_BITS: int = 4
NIBBLE_MASK: int = (1 << NIBBLE_BITS) - 1

# APS6404L in QPI mode: Fast Read (0Bh) and Fast Read Quad (EBh) wait 4 and 6 clocks, Write (02h)
# and Quad Write (38h) are the same command, and a burst wraps inside its 1 KiB page.
COMMAND_NIBBLES: int = 2
ADDRESS_NIBBLES: int = 6
BYTE_NIBBLES: int = 2
READ_WAITS: dict = {QspiCmd.FAST_READ: 4, QspiCmd.FAST_READ_QUAD: 6}
WRITE_COMMANDS: tuple = (QspiCmd.WRITE, QspiCmd.QUAD_WRITE)
PAGE_SIZE: int = 1024


class PsramError(Exception):
    pass


def read_image(path: str, memory: bytearray) -> None:
    with open(path, "rb") as image:
        size: int = image.readinto(memory)
        extra: bytes = image.read(1)
    if (size != MEMORY_SIZE or extra):
        raise PsramError(f"{path} is not a {MEMORY_SIZE} byte image")


class Phase:
    IDLE    = 0
    COMMAND = 1
    ADDRESS = 2
    WAIT    = 3
    READ    = 4
    WRITE   = 5


PHASE_NAMES: tuple = ("idle", "command", "address", "wait", "read", "write")


class PsramModel:

    def __init__(self, device_select: int = 0, read_delay: int = 0, tcem_preset: int = 0) -> None:
        self.device_select: int = device_select
        self.read_delay: int = read_delay
        self.tcem_preset: int = tcem_preset
        self.memory: bytearray = bytearray(MEMORY_SIZE)
        self.cs_mask: int = 1 << UIO_CS[ChipSelect.from_device_select(device_select)]
        self.other_cs: int = CS_MASK & ~self.cs_mask
        # No PSRAM is attached, so tCEM does not apply, but the controller still promises to
        # close every frame within its preset.
        self.max_select: int = 2 * TcemPreset.sck_periods(tcem_preset)
        self.cycle: int = 0
        self.frames: int = 0
        self.last_uio: int = 0xFF
        self.close_frame()


    def load(self, path: str) -> None:
        read_image(path, self.memory)


    def close_frame(self) -> None:
        self.phase: int = Phase.IDLE
        self.start: int = None
        self.command: int = None
        self.address: int = None
        self.write: bool = False
        self.value: int = 0
        self.nibbles: int = 0
        self.wait_left: int = 0
        self.offset: int = 0
        self.half: int = 0
        self.driving: bool = False
        self.out: int = 0
        self.selected_cycles: int = 0


    def describe(self) -> str:
        if (self.phase == Phase.IDLE):
            return "no frame open"
        command: str = "no command" if (self.command is None) else "command " + hex(self.command)
        address: str = "" if (self.address is None) else " at " + hex(self.address)
        return f"{command}{address}, {PHASE_NAMES[self.phase]} phase after {self.offset} bytes, " \
               f"selected at cycle {self.start}"


    def error(self, message: str) -> PsramError:
        return PsramError(f"cycle {self.cycle}: {message} ({self.describe()})")


    def step(self, uio: int) -> int:
        if ((uio & self.other_cs) != self.other_cs):
            raise self.error("a chip select other than the PSRAM's went low")
        if (uio & self.cs_mask):
            if (self.phase != Phase.IDLE):
                self.deselect()
        else:
            if (self.phase == Phase.IDLE):
                self.select(uio)
            self.clock(uio)
        self.last_uio = uio
        self.cycle += 1
        return self.out if (self.driving) else None


    def select(self, uio: int) -> None:
        if (uio & SCK_MASK):
            raise self.error("CS fell with SCK high, but SPI mode 0 needs SCK low")
        self.phase = Phase.COMMAND
        self.start = self.cycle
        self.frames += 1


    def deselect(self) -> None:
        complete: bool = (self.phase == Phase.READ or self.phase == Phase.WRITE) \
            and self.offset > 0 and self.half == 0 and self.nibbles == 0
        if (not complete):
            raise self.error("CS rose in the middle of a phase")
        self.close_frame()


    def clock(self, uio: int) -> None:
        sck: int = uio & SCK_MASK
        last_sck: int = self.last_uio & SCK_MASK
        if (sck and not last_sck):
            # The device samples the levels the master set up before this edge.
            self.rising(UIO_PINS_TO_NIBBLE[self.last_uio])
        elif (last_sck and not sck):
            self.falling()
        self.selected_cycles += 1
        if (self.selected_cycles > self.max_select):
            raise self.error(
                f"CS stayed low for over {self.max_select} cycles, the tCEM preset's limit"
            )


    def rising(self, nibble: int) -> None:
        phase: int = self.phase
        if (phase == Phase.COMMAND or phase == Phase.ADDRESS or phase == Phase.WRITE):
            self.value = (self.value << NIBBLE_BITS) | nibble
            self.nibbles += 1
            if (phase == Phase.COMMAND and self.nibbles == COMMAND_NIBBLES):
                self.decode_command(self.take_value())
            elif (phase == Phase.ADDRESS and self.nibbles == ADDRESS_NIBBLES):
                self.decode_address(self.take_value())
            elif (phase == Phase.WRITE and self.nibbles == BYTE_NIBBLES):
                self.write_byte(self.take_value())
        elif (phase == Phase.WAIT):
            self.wait_left -= 1
            if (self.wait_left == 0):
                self.phase = Phase.READ
        elif (phase == Phase.READ and self.driving):
            self.half += 1
            if (self.half == BYTE_NIBBLES):
                self.check_page()
                self.offset += 1
                self.half = 0


    def falling(self) -> None:
        if (self.phase == Phase.READ):
            byte: int = self.memory[self.location()]
            self.out = (byte >> NIBBLE_BITS) if (self.half == 0) else (byte & NIBBLE_MASK)
            self.driving = True


    def take_value(self) -> int:
        value: int = self.value
        self.value = 0
        self.nibbles = 0
        return value


    def decode_command(self, command: int) -> None:
        self.command = command
        if (command in READ_WAITS):
            self.wait_left = READ_WAITS[command]
        elif (command in WRITE_COMMANDS):
            self.write = True
        else:
            raise self.error("the PSRAM does not implement this command in QPI mode")
        self.phase = Phase.ADDRESS


    def decode_address(self, address: int) -> None:
        if (address >= MEMORY_SIZE):
            raise self.error(f"address {hex(address)} is outside the 64 KiB that MISA addresses")
        self.address = address
        self.phase = Phase.WRITE if (self.write) else Phase.WAIT


    def location(self) -> int:
        base: int = self.address - (self.address % PAGE_SIZE)
        return base + ((self.address % PAGE_SIZE) + self.offset) % PAGE_SIZE


    def check_page(self) -> None:
        if ((self.address % PAGE_SIZE) + self.offset >= PAGE_SIZE):
            raise self.error(f"the burst ran past the end of its {PAGE_SIZE} byte page, so the "
                             f"PSRAM wrapped to {hex(self.location())}")


    def write_byte(self, value: int) -> None:
        self.check_page()
        self.memory[self.location()] = value
        self.offset += 1
