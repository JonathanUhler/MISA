from amaranth import Value
from amaranth.lib.enum import IntEnum


class Op(IntEnum, shape = 4):
    HALT = 0b0000
    ADD  = 0b0001
    ADC  = 0b0010
    SUB  = 0b0011
    SBB  = 0b0100
    AND  = 0b0101
    OR   = 0b0110
    XOR  = 0b0111
    RRC  = 0b1000
    SET  = 0b1001
    LD   = 0b1010
    ST   = 0b1011
    RSR  = 0b1100
    WSR  = 0b1101
    JAL  = 0b1110
    JMP  = 0b1111


class AluOp(IntEnum, shape = 4):
    ADD = Op.ADD
    ADC = Op.ADC
    SUB = Op.SUB
    SBB = Op.SBB
    AND = Op.AND
    OR  = Op.OR
    XOR = Op.XOR
    RRC = Op.RRC


class Flags(IntEnum, shape = 4):
    Z = 0b0001
    C = 0b0010
    N = 0b0100
    V = 0b1000


class CmpFlag(IntEnum, shape = 3):
    ALWAYS        = 0b000
    EQUAL         = 0b001
    NOT_EQUAL     = 0b010
    BELOW         = 0b011
    LESS          = 0b100
    GREATER_EQUAL = 0b101
    ABOVE_EQUAL   = 0b110


class CsrReg(IntEnum, shape = 4):
    SADDR = 0b0001
    RADDR = 0b0010
    FLAGS = 0b0011
    CAUSE = 0b0100
    EXTNS = 0b0101
    FAULT = 0b0110
    RETSC = 0b1000
    RETIR = 0b1001
    RSCIR = 0b1010
    MPUCF = 0b1011
    CNTXT = 0b1111


class FieldMask:

    def bit_index(self) -> int:
        return (self & -self).bit_length() - 1


    def width(self) -> int:
        return (self >> self.bit_index()).bit_length()


    def slice(self, word: Value) -> Value:
        return word[self.bit_index():self.bit_index() + self.width()]


class CntxtField(FieldMask, IntEnum, shape = 16):
    RING     = 0x0001
    EN_IR    = 0x0002
    PEND_IR  = 0x0004
    FLAGS_IR = 0x0F00
    RING_IR  = 0x1000
    IN_IR    = 0x2000
    RING_SC  = 0x4000
    IN_SC    = 0x8000


class MpucfField(FieldMask, IntEnum, shape = 16):
    CAPS  = 0x0007
    INDEX = 0x0018
    SIZE  = 0x00E0
    BASE  = 0xFF00


CNTXT_IMPLEMENTED: int = 0xFF07
CAUSE_IMPLEMENTED: int = 0xFF3F


class Extn(IntEnum, shape = 4):
    DYNAMICHW = 0b0001
    SYSCALL   = 0b0010
    PRIVILEGE = 0b0100
    INTERRUPT = 0b1000


class GpReg(IntEnum, shape = 4):
    R0        = 0b0000
    RA        = 0b0001
    RB        = 0b0010
    RC        = 0b0011
    RD        = 0b0100
    RE        = 0b0101
    RF        = 0b0110
    RU        = 0b0111
    RV        = 0b1000
    RW        = 0b1001
    RX        = 0b1010
    RY        = 0b1011
    RZ        = 0b1100
    RT        = 0b1101
    RSCRATCH0 = 0b1110
    RSCRATCH1 = 0b1111


class FaultKind(IntEnum, shape = 6):
    NOTHING          = 0b000000
    HALT             = 0b000001
    ILLEGAL          = 0b001001
    PRIV_INSTRUCTION = 0b010001
    ADDR_OVERFLOW    = 0b000010
    PC_OVERFLOW      = 0b001010
    PRIV_ACCESS      = 0b010010
    VECTOR_WRITE     = 0b011010
    INVALID_ACCESS   = 0b100010
    UNMAPPED_ADDRESS = 0b101010
    IMPROPER_RETURN  = 0b000011
    COND_RETURN      = 0b001011
    IMPROPER_SYSCALL = 0b010011


class AccessKind(IntEnum, shape = 3):
    EXECUTE = 0b001
    WRITE   = 0b010
    READ    = 0b100


class OverflowKind(IntEnum, shape = 5):
    EXECUTE = AccessKind.EXECUTE
    WRITE   = AccessKind.WRITE
    READ    = AccessKind.READ
    SADDR   = 0b01000
    LINK    = 0b10000


def in_enum(x: Value, enum: IntEnum) -> Value:
    result: Value = Value.cast(0)
    for member in enum:
        result = result | (x == member)
    return result


def in_vector_table(addr: Value) -> Value:
    return addr[4:16] == 0xFFF
