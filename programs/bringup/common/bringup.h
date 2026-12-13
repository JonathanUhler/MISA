#macro STACK_TOP 0x01FF #endm

// Fields of the CNTXT special register, as masks of the 16-bit register value.
#macro CNTXT_RING     0x0001 #endm
#macro CNTXT_EN_IR    0x0002 #endm
#macro CNTXT_PEND_IR  0x0004 #endm
#macro CNTXT_FLAGS_IR 0x0F00 #endm
#macro CNTXT_RING_IR  0x1000 #endm
#macro CNTXT_IN_IR    0x2000 #endm
#macro CNTXT_RING_SC  0x4000 #endm
#macro CNTXT_IN_SC    0x8000 #endm

// A complete CNTXT value with only the ring bit set. Writing it replaces every other CNTXT field,
// including EnIr and the context bits, so it is only suitable outside any context and with
// interrupts disabled.
#macro USER_MODE 0x0001 #endm
