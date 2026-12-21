import MisaSpec.Basic
import MisaSpec.GpReg
import MisaSpec.CsrReg
import MisaSpec.CmpFlag


-- Destination register binders are named rd after the architecture's operand names, which collides
-- with the GpReg.rd constructor
set_option linter.constructorNameAsVariable false


namespace MisaSpec


inductive Inst where
  | halt    (rs : GpReg)
  | add     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | adc     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | sub     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | sbb     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | and     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | or      (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | xor     (rd : GpReg)   (rs1 : GpReg)    (rs2 : GpReg)
  | rrc     (rd : GpReg)   (rs : GpReg)
  | set     (rd : GpReg)   (imm : DataWord)
  | ld      (rd : GpReg)   (rsb : GpReg)    (imm : HalfWord)
  | st      (rd : GpReg)   (rsb : GpReg)    (imm : HalfWord)
  | rsr     (rs1 : GpReg)  (rs2 : GpReg)    (csr : CsrReg)
  | wsr     (rs1 : GpReg)  (rs2 : GpReg)    (csr : CsrReg)
  | jal     (rs1 : GpReg)  (rs2 : GpReg)    (cmp : CmpFlag)
  | jri     (imm : DataWord) (cmp : CmpFlag)
  | jmp     (rs1 : GpReg)  (rs2 : GpReg)    (cmp : CmpFlag)
  | jmpCsr  (csr : CsrReg) (cmp : CmpFlag)
  -- System call extension
  | syscall (rs : GpReg)
  deriving Repr


def Inst.enc : Inst -> InstWord
  | .halt    rs          =>                 0b00000000#8 ++  rs.enc ++ 0b0000#4
  | .add     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0001#4
  | .adc     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0010#4
  | .sub     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0011#4
  | .sbb     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0100#4
  | .and     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0101#4
  | .or      rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0110#4
  | .xor     rd  rs1 rs2 =>          rs2.enc ++  rs1.enc ++  rd.enc ++ 0b0111#4
  | .rrc     rd  rs      =>         0b0000#4 ++   rs.enc ++  rd.enc ++ 0b1000#4
  | .set     rd  imm     =>                          imm ++  rd.enc ++ 0b1001#4
  | .ld      rd  rsb imm =>              imm ++  rsb.enc ++  rd.enc ++ 0b1010#4
  | .st      rd  rsb imm =>              imm ++  rsb.enc ++  rd.enc ++ 0b1011#4
  | .rsr     rs1 rs2 csr =>          csr.enc ++  rs2.enc ++ rs1.enc ++ 0b1100#4
  | .wsr     rs1 rs2 csr =>          csr.enc ++  rs2.enc ++ rs1.enc ++ 0b1101#4
  | .jal     rs1 rs2 cmp => 0b0#1 ++ cmp.enc ++  rs2.enc ++ rs1.enc ++ 0b1110#4
  | .jri     imm cmp     => 0b1#1 ++ cmp.enc ++             imm     ++ 0b1110#4
  | .jmp     rs1 rs2 cmp => 0b0#1 ++ cmp.enc ++  rs2.enc ++ rs1.enc ++ 0b1111#4
  | .jmpCsr  csr cmp     => 0b1#1 ++ cmp.enc ++ 0b0000#4 ++ csr.enc ++ 0b1111#4
  -- System call extension
  | .syscall rs          =>                 0b10000000#8 ++  rs.enc ++ 0b0000#4


def Inst.dec (w : InstWord) : Option Inst := do
  let n0     : HalfWord := w.extractLsb' 0 4
  let n1     : HalfWord := w.extractLsb' 4 4
  let n2     : HalfWord := w.extractLsb' 8 4
  let n3     : HalfWord := w.extractLsb' 12 4
  let w1     : DataWord := w.extractLsb' 8 8
  let mid    : DataWord := w.extractLsb' 4 8
  let cmp    : CmpWord  := w.extractLsb' 12 3
  let target : Bool     := w.getLsbD 15
  match n0 with
  | 0b0000#4 =>
    if w.extractLsb' 8 7 != 0#7 then failure
    else if target then
      return .syscall (<- GpReg.dec n1)
    else
      return .halt (<- GpReg.dec n1)
  | 0b0001#4 => return .add (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0010#4 => return .adc (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0011#4 => return .sub (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0100#4 => return .sbb (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0101#4 => return .and (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0110#4 => return .or  (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b0111#4 => return .xor (<- GpReg.dec n1) (<- GpReg.dec n2) (<- GpReg.dec n3)
  | 0b1000#4 =>
    if n3 != 0b0000#4 then failure
    else return .rrc (<- GpReg.dec n1) (<- GpReg.dec n2)
  | 0b1001#4 => return .set (<- GpReg.dec n1) w1
  | 0b1010#4 => return .ld  (<- GpReg.dec n1) (<- GpReg.dec n2) n3
  | 0b1011#4 => return .st  (<- GpReg.dec n1) (<- GpReg.dec n2) n3
  | 0b1100#4 => return .rsr (<- GpReg.dec n1) (<- GpReg.dec n2) (<- CsrReg.dec n3)
  | 0b1101#4 => return .wsr (<- GpReg.dec n1) (<- GpReg.dec n2) (<- CsrReg.dec n3)
  | 0b1110#4 =>
    if target then return .jri mid (<- CmpFlag.dec cmp)
    else return .jal (<- GpReg.dec n1) (<- GpReg.dec n2) (<- CmpFlag.dec cmp)
  | 0b1111#4 =>
    if target then
      if n2 != 0b0000#4 then failure
      else return .jmpCsr (<- CsrReg.dec n1) (<- CmpFlag.dec cmp)
    else
      return .jmp (<- GpReg.dec n1) (<- GpReg.dec n2) (<- CmpFlag.dec cmp)
  | _  => failure  -- Unreachable


def Inst.csrOperand : Inst -> Option CsrReg
  | .rsr    _ _ csr => some csr
  | .wsr    _ _ csr => some csr
  | .jmpCsr csr _   => some csr
  | _               => none


def Inst.availableUnder (inst : Inst) (extns : CsrExtns) : Bool :=
  match inst with
  -- System call extension
  | .syscall _ => extns.syscall
  | _          =>
    match inst.csrOperand with
    | some csr => csr.availableUnder extns
    | none     => true


def Inst.decUnder (w : InstWord) (extns : CsrExtns) : Option Inst :=
  match Inst.dec w with
  | none      => none
  | some inst => if inst.availableUnder extns then some inst else none


end MisaSpec
