from misa.constants import UIO_NAMES, UIO_SCK, UIO_SD


def nibble_pads(nibble: int) -> int:
    pads: int = 0
    for index, pin in enumerate(UIO_SD):
        pads |= ((nibble >> index) & 1) << pin
    return pads


def pads_nibble(pads: int) -> int:
    nibble: int = 0
    for index, pin in enumerate(UIO_SD):
        nibble |= ((pads >> pin) & 1) << index
    return nibble


SCK_MASK: int = 1 << UIO_SCK
SD_MASK: int = nibble_pads((1 << len(UIO_SD)) - 1)
NIBBLE_PADS: bytes = bytes([nibble_pads(nibble) for nibble in range(1 << len(UIO_SD))])
PAD_NIBBLES: bytes = bytes([pads_nibble(pads) for pads in range(1 << len(UIO_NAMES))])
