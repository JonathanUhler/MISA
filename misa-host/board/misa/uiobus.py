from misa.constants import UIO_CS, UIO_SD, UioPin


def decode_uio(uio: int) -> str:
    return " ".join([UioPin.name(pin) + "=" + str((uio >> pin) & 1) for pin in UioPin.values()])


def uio_nibble_to_pins(nibble: int) -> int:
    pins: int = 0
    for index, pin in enumerate(UIO_SD):
        pins |= ((nibble >> index) & 1) << pin
    return pins


def uio_pins_to_nibble(pins: int) -> int:
    nibble: int = 0
    for index, pin in enumerate(UIO_SD):
        nibble |= ((pins >> pin) & 1) << index
    return nibble


SCK_MASK: int = 1 << UioPin.SCK
CS_MASK: int = sum([1 << pin for pin in UIO_CS.values()])
SD_MASK: int = uio_nibble_to_pins((1 << len(UIO_SD)) - 1)
UIO_NIBBLE_TO_PINS: bytes = bytes(
    [uio_nibble_to_pins(nibble) for nibble in range(1 << len(UIO_SD))]
)
UIO_PINS_TO_NIBBLE: bytes = bytes(
    [uio_pins_to_nibble(pins) for pins in range(1 << len(UioPin.values()))]
)
