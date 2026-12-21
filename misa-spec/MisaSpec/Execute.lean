import MisaSpec.Basic
import MisaSpec.CsrReg
import MisaSpec.CmpFlag
import MisaSpec.Fetch
import MisaSpec.GpReg
import MisaSpec.Inst
import MisaSpec.State


-- Destination register binders are named rd after the architecture's operand names, which collides
-- with the GpReg.rd constructor
set_option linter.constructorNameAsVariable false


namespace MisaSpec


def aluAdd (a : DataWord) (b : DataWord) (cin : Bool) : DataWord × CsrFlags :=
  let wide  : BitVec 9 := a.setWidth 9 + b.setWidth 9 + (if cin then 1 else 0 : BitVec 9)
  let res   : DataWord := wide.setWidth 8
  let flags : CsrFlags :=
    { z := res == 0,
      c := wide.getLsbD 8,
      n := res.getLsbD 7,
      v := (a.getLsbD 7 == b.getLsbD 7) && (b.getLsbD 7 != res.getLsbD 7) }
  (res, flags)


def effAddr (base : AddrWord) (imm : HalfWord) : Option AddrWord :=
  let wide : BitVec 17 := base.setWidth 17 + imm.signExtend 17
  if wide.getLsbD 16 then none else some (wide.setWidth 16)


def relAddr (pc : AddrWord) (imm : DataWord) : Option AddrWord :=
  let wide : BitVec 17 := pc.setWidth 17 + (imm.signExtend 17 <<< 1)
  if wide.getLsbD 16 then none else some (wide.setWidth 16)


def executeHalt (q : State) (rs : GpReg) : State :=
  if q.userMode then
    q.fault CsrCause.privilegedInstruction
  else
    let cause : CsrCause := CsrCause.haltInstruction (q.register rs)
    { (q.writeSpecial .cause cause.enc) with halted := true }


def executeSyscall (q : State) (rs : GpReg) : State :=
  if q.inSyscall || q.inInterrupt then
    q.fault (CsrCause.improperSystemCall q.cntxt.inSc q.cntxt.inIr)
  else
    match linkAddr q.pc with
    | none      => q.fault (CsrCause.addressOverflow .link)
    | some link =>
      match q.readVector 0xFFFA with
      | .error c   => q.faultAt c 0xFFFA
      | .ok target =>
        let cause : CsrCause := CsrCause.haltInstruction (q.register rs)
        let q := (q.writeSpecial .cause cause.enc).writeSpecial .retsc link
        let q := q.writeCntxt (fun c => { c with ringSc := c.ring, ring := false, inSc := true })
        { q with pc := target }


def executeAdd (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let (res, flags) :=
    aluAdd (q.register rs1) (q.register rs2) false
  ((q.writeReg rd res).writeFlags flags).next


def executeAdc (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let (res, flags) :=
    aluAdd (q.register rs1) (q.register rs2) (CsrFlags.dec (q.special .flags)).c
  ((q.writeReg rd res).writeFlags flags).next


def executeSub (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let (res, flags) :=
    aluAdd (q.register rs1) (~~~(q.register rs2)) true
  ((q.writeReg rd res).writeFlags flags).next


def executeSbb (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let (res, flags) :=
    aluAdd (q.register rs1) (~~~(q.register rs2)) (CsrFlags.dec (q.special .flags)).c
  ((q.writeReg rd res).writeFlags flags).next


def executeAnd (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let res   := q.register rs1 &&& q.register rs2
  let flags := { z := res == 0, c := false, n := res.getLsbD 7, v := false }
  ((q.writeReg rd res).writeFlags flags).next


def executeOr (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let res   := q.register rs1 ||| q.register rs2
  let flags := { z := res == 0, c := false, n := res.getLsbD 7, v := false }
  ((q.writeReg rd res).writeFlags flags).next


def executeXor (q : State) (rd : GpReg) (rs1 : GpReg) (rs2 : GpReg) : State :=
  let res   := q.register rs1 ^^^ q.register rs2
  let flags := { z := res == 0, c := false, n := res.getLsbD 7, v := false }
  ((q.writeReg rd res).writeFlags flags).next


def executeRrc (q : State) (rd : GpReg) (rs : GpReg) : State :=
  let a     := q.register rs
  let cin   := (CsrFlags.dec (q.special .flags)).c
  let res   := (if cin then (0x80 : DataWord) else 0) ||| (a >>> 1)
  let flags := { z := res == 0, c := a.getLsbD 0, n := res.getLsbD 7, v := false }
  ((q.writeReg rd res).writeFlags flags).next


def executeSet (q : State) (rd : GpReg) (imm : DataWord) : State :=
  (q.writeReg rd imm).next


def executeLd (q : State) (rd : GpReg) (rsb : GpReg) (imm : HalfWord) : State :=
  match rsb with
  | .rscratch1 =>
    match effAddr (q.special .saddr) imm with
    | none        => q.fault (CsrCause.addressOverflow .saddr)
    | some saddr' =>
      match q.accessFault .read saddr' with
      | some cause => q.fault cause
      | none       =>
        let q := q.writeSpecial .saddr saddr'
        (q.writeReg rd (q.memory saddr')).next
  | _ =>
    let lo := (GpReg.dec (rsb.enc + 1)).getD .r0
    match effAddr (q.register rsb ++ q.register lo) imm with
    | none      => q.fault (CsrCause.addressOverflow (.access .read))
    | some addr =>
      match q.accessFault .read addr with
      | some cause => q.fault cause
      | none       => (q.writeReg rd (q.memory addr)).next


def executeSt (q : State) (rd : GpReg) (rsb : GpReg) (imm : HalfWord) : State :=
  match rsb with
  | .rscratch1 =>
    let saddr : AddrWord := q.special .saddr
    match effAddr saddr imm with
    | none        => q.fault (CsrCause.addressOverflow .saddr)
    | some saddr' =>
      match q.accessFault .write saddr with
      | some cause => q.fault cause
      | none       =>
        let q := q.writeMem saddr (q.register rd)
        (q.writeSpecial .saddr saddr').next
  | _ =>
    let lo := (GpReg.dec (rsb.enc + 1)).getD .r0
    match effAddr (q.register rsb ++ q.register lo) imm with
    | none      => q.fault (CsrCause.addressOverflow (.access .write))
    | some addr =>
      match q.accessFault .write addr with
      | some cause => q.fault cause
      | none       => (q.writeMem addr (q.register rd)).next


def executeRsr (q : State) (rs1 : GpReg) (rs2 : GpReg) (csr : CsrReg) : State :=
  if q.userMode && !csr.userReadable then
    q.fault CsrCause.privilegedInstruction
  else
    let v := q.special csr
    ((q.writeReg rs1 (v.extractLsb' 8 8)).writeReg rs2 (v.extractLsb' 0 8)).next


def executeWsr (q : State) (rs1 : GpReg) (rs2 : GpReg) (csr : CsrReg) : State :=
  if q.userMode && !csr.userWritable then
    q.fault CsrCause.privilegedInstruction
  else
    (q.writeSpecial csr (q.register rs1 ++ q.register rs2)).next


def executeJal (q : State) (rs1 : GpReg) (rs2 : GpReg) (cmp : CmpFlag) : State :=
  if q.check cmp then
    match linkAddr q.pc with
    | none      => q.fault (CsrCause.addressOverflow .link)
    | some link =>
      let target : AddrWord := q.register rs1 ++ q.register rs2
      { (q.writeSpecial .raddr link) with pc := target }
  else
    q.next


def executeJri (q : State) (imm : DataWord) (cmp : CmpFlag) : State :=
  if q.check cmp then
    match relAddr q.pc imm with
    | none        => q.fault (CsrCause.addressOverflow (.access .execute))
    | some target => { q with pc := target }
  else
    q.next


def executeJmp (q : State) (rs1 : GpReg) (rs2 : GpReg) (cmp : CmpFlag) : State :=
  if q.check cmp then
    { q with pc := q.register rs1 ++ q.register rs2 }
  else
    q.next


def executeJmpCsr (q : State) (csr : CsrReg) (cmp : CmpFlag) : State :=
  if q.userMode && !csr.userReadable then
    q.fault CsrCause.privilegedInstruction
  else
    match csr with
    | .retsc =>
      if cmp != .always then
        q.fault (CsrCause.conditionalContextReturn cmp csr)
      else if q.inSyscall && !q.inInterrupt then
        { q.writeCntxt (fun c => { c with ring := c.ringSc, inSc := false })
          with pc := q.special csr }
      else
        q.fault (CsrCause.improperReturnContext q.cntxt.inSc q.cntxt.inIr csr)
    -- Interrupt extension
    | .retir =>
      if cmp != .always then
        q.fault (CsrCause.conditionalContextReturn cmp csr)
      else if q.inInterrupt then
        let rscir : SpecWord := q.special .rscir
        let flags : CsrFlags := CsrFlags.dec (q.cntxt.flagsIr.setWidth 16)
        let q' := ((q.writeReg .rscratch0 (rscir.extractLsb' 8 8)).writeReg
            .rscratch1 (rscir.extractLsb' 0 8)).writeFlags flags
        { q'.writeCntxt (fun c => { c with ring := c.ringIr, inIr := false })
          with pc := q.special csr }
      else
        q.fault (CsrCause.improperReturnContext q.cntxt.inSc q.cntxt.inIr csr)
    | _      =>
      if q.check cmp then
        { q with pc := q.special csr }
      else
        q.next


def decodeAndExecute (q : State) : State :=
  let extns : CsrExtns := CsrExtns.dec (q.special .extns)
  match fetch q with
  | .error cause => q.fault cause
  | .ok word     =>
  match Inst.decUnder word extns with
  | none      => q.fault CsrCause.illegalInstruction
  | some inst =>
    match inst with
    | .halt    rs          => executeHalt   q rs
    | .add     rd  rs1 rs2 => executeAdd    q rd  rs1 rs2
    | .adc     rd  rs1 rs2 => executeAdc    q rd  rs1 rs2
    | .sub     rd  rs1 rs2 => executeSub    q rd  rs1 rs2
    | .sbb     rd  rs1 rs2 => executeSbb    q rd  rs1 rs2
    | .and     rd  rs1 rs2 => executeAnd    q rd  rs1 rs2
    | .or      rd  rs1 rs2 => executeOr     q rd  rs1 rs2
    | .xor     rd  rs1 rs2 => executeXor    q rd  rs1 rs2
    | .rrc     rd  rs      => executeRrc    q rd  rs
    | .set     rd  imm     => executeSet    q rd  imm
    | .ld      rd  rsb imm => executeLd     q rd  rsb imm
    | .st      rd  rsb imm => executeSt     q rd  rsb imm
    | .rsr     rs1 rs2 csr => executeRsr    q rs1 rs2 csr
    | .wsr     rs1 rs2 csr => executeWsr    q rs1 rs2 csr
    | .jal     rs1 rs2 cmp => executeJal    q rs1 rs2 cmp
    | .jri     imm cmp     => executeJri    q imm cmp
    | .jmp     rs1 rs2 cmp => executeJmp    q rs1 rs2 cmp
    | .jmpCsr  csr cmp     => executeJmpCsr q csr cmp
    | .syscall rs          => executeSyscall q rs


def execute (q : State) : State :=
  if q.pc == 0xFFFF#16 then
    q.fault CsrCause.pcOverflow
  else
    decodeAndExecute q


def step (q : State) : State :=
  if q.halted then
    q
  else if q.cntxt.pendIr && q.canInterrupt then
    q.interrupt
  else
    execute q


end MisaSpec
