module Grammar (Extn(..),
                allExtns,
                Program,
                Stat(..),
                Inst(..),
                Op(..),
                GpReg(..),
                WideReg(..),
                CsrReg(..),
                CmpFlag(..),
                Imm(..),
                ImmPart(..),
                Label,
                Dir(..)) where


import Data.Word (Word8, Word16)


data Extn = DynamicHardwareExtn | SystemCallExtn | PrivilegeExtn | InterruptExtn
  deriving (Show, Enum, Bounded, Eq)


allExtns :: [Extn]
allExtns = [minBound..maxBound :: Extn]


type Program = [Stat]


data Stat
  = InstStat Inst
  | LabelStat Label
  | DirStat Dir
  deriving (Show, Eq)


data Inst
  -- Base instructions
  = HaltInst GpReg
  | AddInst  GpReg   GpReg GpReg
  | AdcInst  GpReg   GpReg GpReg
  | SubInst  GpReg   GpReg GpReg
  | SbbInst  GpReg   GpReg GpReg
  | AndInst  GpReg   GpReg GpReg
  | OrInst   GpReg   GpReg GpReg
  | XorInst  GpReg   GpReg GpReg
  | RrcInst  GpReg   GpReg
  | SetInst  GpReg   Imm
  | LdInst   GpReg   GpReg Int
  | StInst   GpReg   GpReg Int
  | RsrInst  CsrReg  GpReg GpReg
  | WsrInst  CsrReg  GpReg GpReg
  | JalInst  CmpFlag GpReg GpReg
  | JmpInst  CmpFlag GpReg GpReg
  | JmpCsrInst CmpFlag CsrReg
  | JriInst  CmpFlag Imm
  -- Pseudo instructions
  | Add2Inst  GpReg   GpReg GpReg GpReg GpReg GpReg
  | And2Inst  GpReg   GpReg GpReg GpReg GpReg GpReg
  | CallInst  Imm
  | ClrInst
  | CmpInst   GpReg   GpReg
  | DecInst   GpReg
  | GotoInst  Imm
  | IncInst   GpReg
  | JaliInst  CmpFlag Imm
  | JmpiInst  CmpFlag Imm
  | MovInst   GpReg   GpReg
  | Mov2Inst  GpReg   GpReg GpReg GpReg
  | NopInst
  | Or2Inst   GpReg   GpReg GpReg GpReg GpReg GpReg
  | PopInst   GpReg
  | Pop2Inst  GpReg   GpReg
  | PopsInst  CsrReg
  | PushInst  GpReg
  | Push2Inst GpReg   GpReg
  | PushsInst CsrReg
  | RetInst
  | Rrc2Inst  GpReg   GpReg GpReg GpReg
  | SallocInst GpReg
  | SfreeInst GpReg
  | Set2Inst  GpReg   GpReg Imm
  | Sub2Inst  GpReg   GpReg GpReg GpReg GpReg GpReg
  | Xor2Inst  GpReg   GpReg GpReg GpReg GpReg GpReg
  -- Syscall call extension
  | SyscallInst GpReg
  | RetsInst
  -- Interrupt extension
  | RetiInst
  deriving (Show, Eq)


data Op
  -- Base instructions
  = HALT | ADD | ADC | SUB | SBB | AND | OR | XOR | RRC | SET | LD | ST | RSR | WSR | JAL | JMP
  | JRI
  -- Pseudo instructions
  | ADD2 | AND2 | CALL | CLR | CMP | DEC | GOTO | INC | JALI | JMPI | MOV | MOV2 | NOP | OR2 | POP
  | POP2 | POPS | PUSH | PUSH2 | PUSHS | RET | RRC2 | SALLOC | SFREE | SET2 | SUB2 | XOR2
  -- System call extension
  | SYSCALL | RETS
  -- Interrupt extension
  | RETI
  deriving (Show, Enum, Bounded)


data GpReg
  = R0 | RA | RB | RC | RD | RE | RF | RU | RV | RW | RX | RY | RZ | RT
  | RSCRATCH0 | RSCRATCH1
  deriving (Show, Enum, Bounded, Eq)


data WideReg
  = RAB | RCD | REF | RUV | RWX | RYZ | RSCRATCH
  | R00 | R0A | R0B | R0C | R0D | R0E | R0F | R0U | R0V | R0W | R0X | R0Y | R0Z | R0T
  deriving (Show, Enum, Bounded)


data CsrReg
  -- Core architecture
  = SADDR | RADDR | FLAGS | CAUSE | EXTNS | FAULT
  -- System call extension
  | RETSC
  -- Interrupt extension
  | RETIR | RSCIR
  -- Privilege extension
  | MPUCF
  -- System call extension, interrupt extension, or privilege extension
  | CNTXT
  deriving (Show, Enum, Bounded, Eq)


data CmpFlag = ALWAYS | EQUAL | NOT_EQUAL | BELOW | LESS | GREATER_EQUAL | ABOVE_EQUAL
  deriving (Show, Enum, Bounded, Eq)


data Imm
  = IntImm ImmPart Int
  | LabelImm ImmPart Label
  deriving (Show, Eq)


data ImmPart
  = Low
  | High
  | Full
  deriving (Show, Eq)


type Label = String


data Dir
  = WordDir Word8
  | ArrayDir [Word8]
  | AddrDir Label
  | AsciiDir String
  | AsciizDir String
  | SpaceDir Word16
  | SectionDir String
  deriving (Show, Eq)
