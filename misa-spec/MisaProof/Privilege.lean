import MisaProof.Vector


namespace MisaSpec


/-
CNTXT under the writes an instruction can perform. Only a write naming CNTXT itself, a processor
update through writeCntxt, and setPendIr change it, and of those only setPendIr reaches PendIr.
-/


theorem State.writeReg_cntxt (q : State) (r : GpReg) (v : DataWord) :
    (q.writeReg r v).cntxt = q.cntxt := by
  simp only [State.cntxt, State.writeReg_special]


theorem State.writeFlags_cntxt (q : State) (f : CsrFlags) : (q.writeFlags f).cntxt = q.cntxt := by
  simp only [State.cntxt]
  rw [State.writeFlags_other q CsrReg.cntxt f (by decide)]


theorem State.writeMem_cntxt (q : State) (a : AddrWord) (v : DataWord) :
    (q.writeMem a v).cntxt = q.cntxt :=
  rfl


theorem State.writeSpecial_cntxt_other (q : State) (c : CsrReg) (v : SpecWord)
    (h : Ne c CsrReg.cntxt) :
    (q.writeSpecial c v).cntxt = q.cntxt := by
  simp only [State.cntxt]
  rw [State.writeSpecial_other q c CsrReg.cntxt v (Ne.symm h)]


theorem State.special_with_pc (q : State) (t : AddrWord) (c : CsrReg) :
    ({ q with pc := t } : State).special c = q.special c :=
  rfl


theorem State.cntxt_with_pc (q : State) (t : AddrWord) :
    ({ q with pc := t } : State).cntxt = q.cntxt :=
  rfl


theorem State.cntxt_with_halted (q : State) (b : Bool) :
    ({ q with halted := b } : State).cntxt = q.cntxt :=
  rfl


-- No special register write changes PendIr, including a write to CNTXT itself
theorem State.writeSpecial_pendIr (q : State) (c : CsrReg) (v : SpecWord) :
    (q.writeSpecial c v).cntxt.pendIr = q.cntxt.pendIr := by
  by_cases h : c = CsrReg.cntxt
  case pos =>
    subst h
    simp only [State.cntxt]
    rw [State.writeSpecial_cntxt]
    exact CsrCntxt.merge_pendIr _ _ _
  case neg => rw [State.writeSpecial_cntxt_other q c v h]


theorem State.writeCntxt_pendIr (q : State) (f : CsrCntxt -> CsrCntxt) :
    (q.writeCntxt f).cntxt.pendIr = q.cntxt.pendIr :=
  State.writeSpecial_pendIr q CsrReg.cntxt _


theorem State.faultAt_pendIr (q : State) (c : CsrCause) (loc : AddrWord) :
    (q.faultAt c loc).cntxt.pendIr = q.cntxt.pendIr := by
  rw [faultAt_cntxt]
  rfl


theorem State.fault_pendIr (q : State) (c : CsrCause) :
    (q.fault c).cntxt.pendIr = q.cntxt.pendIr :=
  State.faultAt_pendIr q c q.pc


theorem State.next_pendIr (q : State) : (State.next q).cntxt.pendIr = q.cntxt.pendIr := by
  simp only [State.next]
  split
  next => exact State.fault_pendIr q _
  next => rfl


-- A fault leaves EXTNS unchanged, so the extensions it ran under are the ones its successor sees
theorem State.faultAt_extns (q : State) (c : CsrCause) (loc : AddrWord) :
    (q.faultAt c loc).special CsrReg.extns = q.special CsrReg.extns :=
  (faultAt_frame q c loc).2.2.2.2.2.2.1


-- The privilege level after a processor update of CNTXT which clears the ring bit is Machine Mode:
-- the clear lands while the Privilege Extension is enabled, and the level is Machine Mode whatever
-- the ring bit holds while it is disabled
theorem userMode_after_ring_clear (q : State) (q' : State) (c' : CsrCntxt) (hc : c'.ring = false)
    (he : q'.special CsrReg.extns = q.special CsrReg.extns)
    (hx : q'.cntxt = CsrCntxt.applyWrite q.cntxt c' (CsrExtns.dec (q.special CsrReg.extns))) :
    q'.userMode = false := by
  simp only [State.userMode, he, hx, CsrCntxt.applyWrite, hc]
  cases (CsrExtns.dec (q.special CsrReg.extns)).privilege <;> simp


-- Taking a fault leaves the processor in Machine Mode
theorem faultAt_enters_machine_mode (q : State) (c : CsrCause) (loc : AddrWord) :
    (q.faultAt c loc).userMode = false :=
  userMode_after_ring_clear q _ _ rfl (State.faultAt_extns q c loc) (faultAt_cntxt q c loc)


theorem fault_enters_machine_mode (q : State) (c : CsrCause) : (q.fault c).userMode = false :=
  faultAt_enters_machine_mode q c q.pc


-- A SYSCALL that enters its handler saves the ring bit into RingSc and clears it (both only while
-- the Privilege Extension is enabled) and enters the system call context (only while the System
-- Call Extension is enabled)
theorem syscall_saves_state (q : State) (rs : GpReg)
    (hs : q.inSyscall = false) (hi : q.inInterrupt = false) (hpc : q.pc < 0xFFFE#16)
    (hv : q.syscallVectorReadable) :
    (executeSyscall q rs).cntxt
      = CsrCntxt.applyWrite q.cntxt { q.cntxt with ringSc := q.cntxt.ring, ring := false,
                                                   inSc := true }
          (CsrExtns.dec (q.special CsrReg.extns)) := by
  have hr : q.readVector 0xFFFA = Except.ok q.syscallVector := hv
  simp only [executeSyscall, hr, hs, hi, linkAddr_of_lt q.pc hpc, Bool.or_self, Bool.false_eq_true,
             ite_false]
  rw [State.cntxt_with_pc, State.writeCntxt_cntxt,
      State.writeSpecial_cntxt_other _ CsrReg.retsc _ (by decide),
      State.writeSpecial_cntxt_other _ CsrReg.cause _ (by decide),
      State.writeSpecial_other _ CsrReg.retsc CsrReg.extns _ (by decide),
      State.writeSpecial_other _ CsrReg.cause CsrReg.extns _ (by decide)]


-- A SYSCALL leaves the processor in Machine Mode whichever way it ends: entering its handler, or
-- faulting on a nested call, on a link overflow, or on a syscall vector it cannot read
theorem syscall_enters_machine_mode (q : State) (rs : GpReg) :
    (executeSyscall q rs).userMode = false := by
  simp only [executeSyscall]
  split
  next => exact faultAt_enters_machine_mode _ _ _
  next =>
    split
    next => exact faultAt_enters_machine_mode _ _ _
    next =>
      split
      next => exact faultAt_enters_machine_mode _ _ _
      next =>
        refine userMode_after_ring_clear q _ { q.cntxt with ringSc := q.cntxt.ring, ring := false,
                                                             inSc := true } rfl ?_ ?_
        next =>
          rw [State.special_with_pc, State.writeCntxt_other _ _ CsrReg.extns (by decide),
              State.writeSpecial_other _ CsrReg.retsc CsrReg.extns _ (by decide),
              State.writeSpecial_other _ CsrReg.cause CsrReg.extns _ (by decide)]
        next =>
          rw [State.cntxt_with_pc, State.writeCntxt_cntxt,
              State.writeSpecial_cntxt_other _ CsrReg.retsc _ (by decide),
              State.writeSpecial_cntxt_other _ CsrReg.cause _ (by decide),
              State.writeSpecial_other _ CsrReg.retsc CsrReg.extns _ (by decide),
              State.writeSpecial_other _ CsrReg.cause CsrReg.extns _ (by decide)]


-- Taking an interrupt saves RSCRATCH into RSCIR, the preempted program counter into RETIR, FLAGS
-- into FlagsIr, and the ring bit into RingIr (only while the Privilege Extension is enabled), clears
-- the ring bit, enters the interrupt context, and clears the pending interrupt
theorem interrupt_saves_state (q : State) (hv : q.intVectorReadable) :
    q.interrupt.special CsrReg.rscir = q.register GpReg.rscratch0 ++ q.register GpReg.rscratch1
      /\ q.interrupt.special CsrReg.retir = q.pc
      /\ q.interrupt.cntxt
           = { CsrCntxt.applyWrite q.cntxt
                 { q.cntxt with ringIr := q.cntxt.ring, ring := false,
                                flagsIr := (q.special CsrReg.flags).extractLsb' 0 4, inIr := true }
                 (CsrExtns.dec (q.special CsrReg.extns))
               with pendIr := false } := by
  have h : q.readVector 0xFFF8 = Except.ok q.intVector := hv
  refine And.intro ?_ (And.intro ?_ ?_)
  next =>
    simp only [State.interrupt, h]
    simp [State.writeSpecial, CsrReg.enc, CsrReg.writeMask, State.special, State.setCsr] <;>
      bv_decide
  next =>
    simp only [State.interrupt, h]
    simp [State.writeSpecial, CsrReg.enc, CsrReg.writeMask, State.special, State.setCsr] <;>
      bv_decide
  next =>
    simp only [State.interrupt, h]
    rw [State.cntxt_with_pc, State.writeSpecial_cntxt_other _ CsrReg.retir _ (by decide),
        State.writeSpecial_cntxt_other _ CsrReg.rscir _ (by decide), State.setPendIr_cntxt,
        State.writeCntxt_cntxt]


-- Taking an interrupt leaves EXTNS unchanged, whether it enters the handler or faults
theorem interrupt_extns (q : State) :
    q.interrupt.special CsrReg.extns = q.special CsrReg.extns := by
  simp only [State.interrupt]
  split
  next =>
    rw [State.special_with_pc, State.writeSpecial_other _ CsrReg.retir CsrReg.extns _ (by decide),
        State.writeSpecial_other _ CsrReg.rscir CsrReg.extns _ (by decide),
        State.setPendIr_other _ false CsrReg.extns (by decide),
        State.writeCntxt_other _ _ CsrReg.extns (by decide)]
  next =>
    rw [State.faultAt_extns]
    exact State.setPendIr_other q false CsrReg.extns (by decide)


-- Taking an interrupt leaves the processor in Machine Mode, whether it enters its handler or faults
-- on an interrupt vector it cannot read
theorem interrupt_enters_machine_mode (q : State) : q.interrupt.userMode = false := by
  cases h : q.readVector 0xFFF8 with
  | error c =>
    rw [interrupt_vector_unreadable_faults q c h]
    exact faultAt_enters_machine_mode _ _ _
  | ok t =>
    have hv : q.intVectorReadable := by
      have ha : (0xFFF8 : AddrWord) + 1 = 0xFFF9 := by bv_decide
      have ht := readVector_ok_value q 0xFFF8 t h
      rw [ha] at ht
      have hiv : q.intVector = t := ht
      show q.readVector 0xFFF8 = Except.ok q.intVector
      rw [hiv]
      exact h
    have hs := (interrupt_saves_state q hv).2.2
    simp only [State.userMode, interrupt_extns, hs, CsrCntxt.applyWrite]
    cases (CsrExtns.dec (q.special CsrReg.extns)).privilege <;> simp


-- While the Privilege Extension is disabled a fault leaves CNTXT unchanged, since a disabled
-- extension keeps the contents of the fields it defines until it is re-enabled. The processor is
-- already in Machine Mode by the definition of the privilege level, so there is nothing for the trap
-- to drop to.
theorem fault_preserves_cntxt_when_privilege_disabled (q : State) (c : CsrCause)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = false) :
    (q.fault c).cntxt = q.cntxt := by
  simp only [State.fault, faultAt_cntxt, CsrCntxt.applyWrite, h]
  simp


-- Taking an interrupt with the Privilege Extension disabled neither clears the ring bit nor saves
-- it into RingIr, so enabling the extension inside the handler leaves RETI to restore whatever
-- RingIr held before
theorem interrupt_entry_with_p_disabled_preserves_ringIr (q : State) (hv : q.intVectorReadable)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = false) :
    q.interrupt.cntxt.ring = q.cntxt.ring /\ q.interrupt.cntxt.ringIr = q.cntxt.ringIr := by
  simp [(interrupt_saves_state q hv).2.2, CsrCntxt.applyWrite, h]


-- A SYSCALL with the Privilege Extension disabled neither clears the ring bit nor saves it into
-- RingSc
theorem syscall_entry_with_p_disabled_preserves_ringSc (q : State) (rs : GpReg)
    (hs : q.inSyscall = false) (hi : q.inInterrupt = false) (hpc : q.pc < 0xFFFE#16)
    (hv : q.syscallVectorReadable)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = false) :
    (executeSyscall q rs).cntxt.ring = q.cntxt.ring
      /\ (executeSyscall q rs).cntxt.ringSc = q.cntxt.ringSc := by
  simp [syscall_saves_state q rs hs hi hpc hv, CsrCntxt.applyWrite, h]


-- A special register write that names neither CNTXT nor EXTNS leaves the privilege level unchanged
theorem writeSpecial_userMode (q : State) (c : CsrReg) (v : SpecWord)
    (hp : Ne c CsrReg.cntxt) (he : Ne c CsrReg.extns) :
    (q.writeSpecial c v).userMode = q.userMode := by
  simp only [State.userMode]
  rw [State.writeSpecial_other q c CsrReg.extns v (Ne.symm he),
      State.writeSpecial_cntxt_other q c v hp]


-- A WSR that User Mode is permitted to perform names neither CNTXT nor EXTNS, so it cannot raise
-- the privilege level
theorem wsr_user_preserves_userMode (q : State) (v : SpecWord) (csr : CsrReg)
    (hu : q.userMode = true) (hg : Not ((q.userMode && !csr.userWritable) = true)) :
    (q.writeSpecial csr v).userMode = q.userMode := by
  have hw : csr.userWritable = true := by
    rw [hu] at hg
    simp at hg
    exact hg
  cases csr
  case saddr => exact writeSpecial_userMode q CsrReg.saddr v (by decide) (by decide)
  case raddr => exact writeSpecial_userMode q CsrReg.raddr v (by decide) (by decide)
  case flags => exact writeSpecial_userMode q CsrReg.flags v (by decide) (by decide)
  all_goals simp [CsrReg.userWritable] at hw


-- Control has reached the fault handler at the given address, or the fault could not read that
-- address and the processor halted, which is the only other way a fault can end. Both outcomes
-- leave Machine Mode behind, so both are outside the reach of the User Mode program that faulted.
def State.inFaultHandlerAt (q : State) (target : AddrWord) : Prop :=
  q.pc = target \/ q.halted = true


-- The same, measured against the fault handler address the state itself reads
def State.inFaultHandler (q : State) : Prop :=
  q.inFaultHandlerAt q.faultVector


-- A fault either lands on the fault handler address as the faulted state reads it, or halts
theorem faultAt_enters_fault_handler (q : State) (c : CsrCause) (loc : AddrWord) :
    (q.faultAt c loc).inFaultHandler := by
  simp only [State.inFaultHandler, State.inFaultHandlerAt, State.faultVector]
  rw [(faultAt_frame q c loc).2.1 0xFFFD, (faultAt_frame q c loc).2.1 0xFFFC]
  exact faultAt_enters_handler_or_halts q c loc


theorem fault_enters_fault_handler (q : State) (c : CsrCause) : (q.fault c).inFaultHandler :=
  faultAt_enters_fault_handler q c q.pc


-- An interrupt whose handler address can be read lands on that address as the interrupted state
-- reads it
theorem interrupt_pc_eq_intVector (q : State) (hv : q.intVectorReadable) :
    q.interrupt.pc = q.interrupt.intVector := by
  have h : q.readVector 0xFFF8 = Except.ok q.intVector := hv
  simp only [State.interrupt, h, State.intVector, State.memory]
  simp [State.writeCntxt, State.setPendIr, State.writeSpecial, State.setCsr]


-- An interrupt is contained the same way a fault is: it lands on the interrupt handler address, or
-- the vector could not be read and it is the fault handler, or a halt, that it reaches instead
theorem interrupt_contained (q : State) :
    q.interrupt.pc = q.interrupt.intVector \/ q.interrupt.inFaultHandler := by
  cases h : q.readVector 0xFFF8 with
  | error c =>
    simp only [State.interrupt, h]
    exact Or.inr (faultAt_enters_fault_handler _ _ _)
  | ok t     =>
    have ha : (0xFFF8 : AddrWord) + 1 = 0xFFF9 := by bv_decide
    have ht := readVector_ok_value q 0xFFF8 t h
    rw [ha] at ht
    have hiv : q.intVector = t := ht
    refine Or.inl (interrupt_pc_eq_intVector q ?_)
    show q.readVector 0xFFF8 = Except.ok q.intVector
    rw [hiv]
    exact h


-- The program counter increment either keeps the privilege level or raises a PC overflow, which
-- lands in the fault handler or halts
theorem next_contained (s : State) (h : s.userMode = true) :
    (State.next s).userMode = true \/ (State.next s).inFaultHandler := by
  simp only [State.next]
  split
  next => exact Or.inr (fault_enters_fault_handler s CsrCause.pcOverflow)
  next => exact Or.inl h


-- Reaching the program counter increment from a state with s's privilege level is contained
theorem next_contained3 (s : State) (t : State) (hu : s.userMode = true)
    (h : t.userMode = s.userMode) :
    (State.next t).userMode = true
      \/ (State.next t).inFaultHandler
      \/ (State.next t).pc = (State.next t).syscallVector := by
  refine ((next_contained t ?_).imp id Or.inl)
  rw [h]
  exact hu


-- A JMP naming a special register that User Mode is permitted to read names neither RETSC nor
-- RETIR, since neither is user readable
theorem jmpCsr_user_readable (q : State) (csr : CsrReg) (hu : q.userMode = true)
    (hg : Not ((q.userMode && !csr.userReadable) = true)) : csr.userReadable = true := by
  rw [hu] at hg
  simp at hg
  exact hg


-- Executing an instruction in User Mode either leaves the privilege level alone or lands in the
-- fault or system call handler, so no instruction available to User Mode raises its own privilege.
-- A fault which cannot read its own handler address halts instead, which the fault disjunct covers
-- and which is no escape either. Each instruction is unfolded inside its own branch: unfolding all
-- nineteen into one goal before splitting is too large to elaborate.
theorem decodeAndExecute_contained (s : State) (hu : s.userMode = true) :
    (decodeAndExecute s).userMode = true
      \/ (decodeAndExecute s).inFaultHandler
      \/ (decodeAndExecute s).pc = (decodeAndExecute s).syscallVector := by
  simp only [decodeAndExecute]
  split
  -- the fetch itself faults
  next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
  next =>
  split
  -- the instruction word does not decode
  next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
  next =>
    split
    -- HALT is privileged, so User Mode only ever faults on it
    next =>
      simp only [executeHalt, hu]
      exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
    -- the eight register and flag writing instructions, then SET
    next =>
      simp only [executeAdd]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeAdc]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeSub]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeSbb]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeAnd]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeOr]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeXor]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeRrc]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special, CsrReg.enc]
    next =>
      simp only [executeSet]
      refine next_contained3 s _ hu ?_
      simp [State.userMode, State.cntxt, State.writeReg_special]
    -- LD and ST, each with a stack and a register base form
    next =>
      simp only [executeLd]
      repeat (any_goals split)
      all_goals first
        | exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
        | (refine next_contained3 s _ hu ?_
           simp [State.userMode, State.cntxt, State.writeReg_special, State.writeSpecial_other])
    next =>
      simp only [executeSt]
      repeat (any_goals split)
      all_goals first
        | exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
        | (refine next_contained3 s _ hu ?_
           simp [State.userMode, State.cntxt, State.writeSpecial_other, State.writeMem])
    -- RSR only reads, and WSR can only name a register User Mode may write
    next =>
      simp only [executeRsr]
      split
      next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
      next =>
        refine next_contained3 s _ hu ?_
        simp [State.userMode, State.cntxt, State.writeReg_special]
    next =>
      simp only [executeWsr]
      split
      next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
      next hg =>
        refine next_contained3 s _ hu ?_
        exact wsr_user_preserves_userMode s _ _ hu hg
    -- JAL, JRI, and JMP reach either their target or the increment, unless JAL's link or JRI's
    -- target leaves the address range
    next =>
      simp only [executeJal]
      split
      next =>
        split
        -- the link register computation overflows, so the JAL faults instead of branching
        next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
        next link _ =>
          refine Or.inl ?_
          rw [<- hu]
          exact writeSpecial_userMode s CsrReg.raddr link (by decide) (by decide)
      next =>
        refine next_contained3 s _ hu ?_
        rfl
    next =>
      simp only [executeJri]
      split
      next =>
        split
        next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
        next =>
          refine Or.inl ?_
          exact hu
      next =>
        refine next_contained3 s _ hu ?_
        rfl
    next =>
      simp only [executeJmp]
      split
      next =>
        refine Or.inl ?_
        exact hu
      next =>
        refine next_contained3 s _ hu ?_
        rfl
    -- the special register variant of JMP, whose two context targets User Mode cannot read
    next =>
      simp only [executeJmpCsr]
      split
      next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
      next hg =>
        have hr := jmpCsr_user_readable s _ hu hg
        split
        next => simp [CsrReg.userReadable] at hr
        next => simp [CsrReg.userReadable] at hr
        next =>
          split
          next =>
            refine Or.inl ?_
            exact hu
          next =>
            refine next_contained3 s _ hu ?_
            rfl
    -- SYSCALL either faults on a nested call or lands in its handler
    next =>
      simp only [executeSyscall]
      split
      next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
      next =>
        split
        -- the link register computation overflows, so the SYSCALL faults instead of entering
        next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
        next =>
          split
          -- the syscall handler address cannot be read, so the SYSCALL faults instead of entering
          next => exact Or.inr (Or.inl (faultAt_enters_fault_handler _ _ _))
          next t hok =>
            have ha : (0xFFFA : AddrWord) + 1 = 0xFFFB := by bv_decide
            have ht := readVector_ok_value s 0xFFFA t hok
            rw [ha] at ht
            refine Or.inr (Or.inr ?_)
            simp only [State.syscallVector, State.writeCntxt, State.writeSpecial, State.special,
                       State.setCsr]
            exact ht.symm


-- Fetching and executing in User Mode either leaves the privilege level alone or lands in the
-- fault or system call handler, or halts on a fault handler address it cannot read
theorem execute_contained (s : State) (hu : s.userMode = true) :
    (execute s).userMode = true
      \/ (execute s).inFaultHandler
      \/ (execute s).pc = (execute s).syscallVector := by
  simp only [execute]
  split
  next => exact Or.inr (Or.inl (fault_enters_fault_handler _ _))
  next => exact decodeAndExecute_contained s hu


-- A step taken in User Mode either stays in User Mode, ends up in one of the three trap handlers,
-- or halts because a fault could not read its handler address, so User Mode cannot raise its own
-- privilege. The handler it lands in is the one the program started with, because a store into the
-- reset vector table faults instead of writing; without that guarantee a User Mode store could
-- repoint a vector and the trap would then enter Machine Mode at an address the program chose.
theorem user_cannot_escalate (q : State) (_hwf : q.WF) (hh : q.halted = false)
    (hu : q.userMode = true) :
    (step q).userMode = true
      \/ (step q).inFaultHandlerAt q.faultVector
      \/ (step q).pc = q.syscallVector
      \/ (step q).pc = q.intVector := by
  -- the vector table the step lands on is the one the program started with
  have hvt := step_preserves_vector_table q
  have hfv : (step q).faultVector = q.faultVector := hvt.1
  have hsv : (step q).syscallVector = q.syscallVector := hvt.2.1
  have hiv : (step q).intVector = q.intVector := hvt.2.2.1
  -- the step lands in whichever handler the state it reaches reads, which the vector table result
  -- above ties back to the table the program started with
  have hpost : (step q).userMode = true
      \/ (step q).inFaultHandlerAt (step q).faultVector
      \/ (step q).pc = (step q).syscallVector
      \/ (step q).pc = (step q).intVector := by
    simp only [step, hh]
    split
    next hc => simp at hc
    next =>
      split
      next =>
        cases interrupt_contained q with
        | inl hiv' => exact Or.inr (Or.inr (Or.inr hiv'))
        | inr hfh  => exact Or.inr (Or.inl hfh)
      next => exact Or.imp id (fun h => Or.imp id Or.inl h) (execute_contained q hu)
  rw [hfv, hsv, hiv] at hpost
  exact hpost



-- The special registers readable from User Mode are SADDR, RADDR, FLAGS, and CNTXT
theorem userReadable_table (csr : CsrReg) :
    csr.userReadable
      = (decide (csr = CsrReg.saddr) || decide (csr = CsrReg.raddr)
         || decide (csr = CsrReg.flags) || decide (csr = CsrReg.cntxt)) := by
  cases csr <;> decide


-- The special registers writable from User Mode are SADDR, RADDR, and FLAGS
theorem userWritable_table (csr : CsrReg) :
    csr.userWritable
      = (decide (csr = CsrReg.saddr) || decide (csr = CsrReg.raddr)
         || decide (csr = CsrReg.flags)) := by
  cases csr <;> decide


-- Every special register writable from User Mode is also readable from User Mode
theorem userWritable_subset_userReadable (csr : CsrReg) (h : csr.userWritable = true) :
    csr.userReadable = true := by
  cases csr
  case saddr => rfl
  case raddr => rfl
  case flags => rfl
  all_goals simp [CsrReg.userWritable] at h


-- CNTXT is readable but not writable from User Mode, so User Mode can see its own privilege level
-- but not change it (CX-04)
theorem cntxt_readable_not_writable :
    CsrReg.cntxt.userReadable = true /\ CsrReg.cntxt.userWritable = false :=
  And.intro rfl rfl


-- EXTNS is not writable from User Mode, so User Mode cannot disable the Privilege Extension to
-- escape it
theorem extns_not_userWritable : CsrReg.extns.userWritable = false :=
  rfl


-- A JMP to RETSC from User Mode raises a privileged instruction fault, which takes precedence over
-- both of the control event faults that target could otherwise raise
theorem jmpCsr_privilege_precedence_retsc (q : State) (cmp : CmpFlag) (hu : q.userMode = true) :
    executeJmpCsr q CsrReg.retsc cmp = q.fault CsrCause.privilegedInstruction := by
  simp [executeJmpCsr, hu, CsrReg.userReadable]


-- A JMP to RETIR from User Mode raises a privileged instruction fault, which takes precedence over
-- both of the control event faults that target could otherwise raise
theorem jmpCsr_privilege_precedence_retir (q : State) (cmp : CmpFlag) (hu : q.userMode = true) :
    executeJmpCsr q CsrReg.retir cmp = q.fault CsrCause.privilegedInstruction := by
  simp [executeJmpCsr, hu, CsrReg.userReadable]


-- A JMP to RETSC or RETIR with a comparison other than ALWAYS raises a conditional context return
-- fault whether or not the comparison evaluates true, because the fault is a property of the
-- instruction encoding
theorem conditional_context_return_unconditional (q : State) (csr : CsrReg) (cmp : CmpFlag)
    (hu : q.userMode = false) (hc : Ne cmp CmpFlag.always)
    (h : csr = CsrReg.retsc \/ csr = CsrReg.retir) :
    executeJmpCsr q csr cmp = q.fault (CsrCause.conditionalContextReturn cmp csr) := by
  cases h with
  | inl he =>
    subst he
    simp [executeJmpCsr, hu, hc]
  | inr he =>
    subst he
    simp [executeJmpCsr, hu, hc]


-- A HALT in User Mode raises a privileged instruction fault
theorem halt_privileged_in_user_mode (q : State) (rs : GpReg) (hu : q.userMode = true) :
    executeHalt q rs = q.fault CsrCause.privilegedInstruction := by
  simp [executeHalt, hu]


-- A SYSCALL in User Mode is not privileged, since it is how User Mode reaches Machine Mode
theorem syscall_allowed_in_user_mode (q : State) (rs : GpReg) (_hu : q.userMode = true)
    (hS : (CsrExtns.dec (q.special CsrReg.extns)).syscall = true)
    (hs : q.inSyscall = false) (hi : q.inInterrupt = false) (hpc : q.pc < 0xFFFE#16)
    (hv : q.syscallVectorReadable) :
    Ne (executeSyscall q rs) (q.fault CsrCause.privilegedInstruction) := by
  intro he
  have hext : (executeSyscall q rs).special CsrReg.extns = q.special CsrReg.extns := by
    rw [he]
    exact State.faultAt_extns q _ _
  have h1 : (executeSyscall q rs).inSyscall = true := by
    simp only [State.inSyscall, hext, syscall_saves_state q rs hs hi hpc hv, CsrCntxt.applyWrite,
               hS]
    simp
  rw [he, (fault_preserves_context q CsrCause.privilegedInstruction).1, hs] at h1
  simp at h1


-- An interrupt vector that can be read makes the interrupt handler address readable
theorem intVectorReadable_of_ok (q : State) (t : AddrWord) (h : q.readVector 0xFFF8 = Except.ok t) :
    q.intVectorReadable := by
  have ha : (0xFFF8 : AddrWord) + 1 = 0xFFF9 := by bv_decide
  have ht := readVector_ok_value q 0xFFF8 t h
  rw [ha] at ht
  have hiv : q.intVector = t := ht
  show q.readVector 0xFFF8 = Except.ok q.intVector
  rw [hiv]
  exact h


-- Taking an interrupt sets RETIR to the address of the preempted instruction, so the return
-- resumes with that instruction rather than skipping it
theorem interrupt_saves_preempted_pc (q : State) (hv : q.intVectorReadable) :
    q.interrupt.special CsrReg.retir = q.pc :=
  (interrupt_saves_state q hv).2.1


-- A SYSCALL sets RETSC to the address after itself, since the SYSCALL is the instruction that
-- entered the context
theorem syscall_saves_next_pc (q : State) (rs : GpReg)
    (hs : q.inSyscall = false) (hi : q.inInterrupt = false) (hpc : q.pc < 0xFFFE#16)
    (hv : q.syscallVectorReadable) :
    (executeSyscall q rs).special CsrReg.retsc = q.pc + 2 := by
  have hr : q.readVector 0xFFFA = Except.ok q.syscallVector := hv
  simp only [executeSyscall, hr]
  simp [hs, hi, linkAddr_of_lt q.pc hpc, State.writeCntxt, State.writeSpecial, CsrReg.enc,
        CsrReg.writeMask, State.special, State.setCsr] <;> bv_decide


-- Taking an interrupt continues execution at the interrupt handler address in the reset vector
-- table
theorem interrupt_jumps_to_vector (q : State) (hv : q.intVectorReadable) :
    q.interrupt.pc = q.intVector := by
  have h : q.readVector 0xFFF8 = Except.ok q.intVector := hv
  simp only [State.interrupt, h, State.intVector, State.memory]


-- A SYSCALL continues execution at the syscall handler address in the reset vector table
theorem syscall_jumps_to_vector (q : State) (rs : GpReg)
    (hs : q.inSyscall = false) (hi : q.inInterrupt = false) (hpc : q.pc < 0xFFFE#16)
    (hv : q.syscallVectorReadable) :
    (executeSyscall q rs).pc = q.syscallVector := by
  have hr : q.readVector 0xFFFA = Except.ok q.syscallVector := hv
  simp only [executeSyscall, hr]
  simp [hs, hi, linkAddr_of_lt q.pc hpc, State.syscallVector]


-- Taking an interrupt leaves CAUSE unchanged, unlike a system call or a fault (CX-23)
theorem interrupt_preserves_cause (q : State) (hv : q.intVectorReadable) :
    q.interrupt.special CsrReg.cause = q.special CsrReg.cause := by
  have h : q.readVector 0xFFF8 = Except.ok q.intVector := hv
  simp only [State.interrupt, h, State.intVector, State.memory]
  simp [State.writeCntxt, State.setPendIr, State.writeSpecial, CsrReg.enc, State.special,
        State.setCsr]


-- Taking an interrupt leaves the system call state alone: RETSC, RingSc, and InSc, so an interrupt
-- inside a system call context does not disturb what the system call return will restore (CX-26)
theorem interrupt_preserves_syscall_state (q : State) (hv : q.intVectorReadable) :
    q.interrupt.special CsrReg.retsc = q.special CsrReg.retsc
      /\ q.interrupt.cntxt.ringSc = q.cntxt.ringSc
      /\ q.interrupt.cntxt.inSc = q.cntxt.inSc := by
  have h : q.readVector 0xFFF8 = Except.ok q.intVector := hv
  refine And.intro ?_ ?_
  next =>
    simp only [State.interrupt, h]
    simp [State.writeCntxt, State.setPendIr, State.writeSpecial, CsrReg.enc, State.special,
          State.setCsr]
  next => simp [(interrupt_saves_state q hv).2.2, CsrCntxt.applyWrite]


-- Taking an interrupt does not change whether the processor is in a system call context
theorem interrupt_preserves_syscall_context (q : State) :
    q.interrupt.inSyscall = q.inSyscall := by
  cases h : q.readVector 0xFFF8 with
  | error c =>
    rw [interrupt_vector_unreadable_faults q c h, (faultAt_preserves_context _ c 0xFFF8).1]
    simp only [State.inSyscall, State.setPendIr_cntxt,
               State.setPendIr_other q false CsrReg.extns (by decide)]
  | ok t =>
    have hv := intVectorReadable_of_ok q t h
    simp only [State.inSyscall, interrupt_extns, (interrupt_saves_state q hv).2.2,
               CsrCntxt.applyWrite]
    simp


-- A JMP to RETIR from an interrupt context restores RSCRATCH0 and RSCRATCH1 from RSCIR, FLAGS from
-- FlagsIr, and the ring bit from RingIr (only while the Privilege Extension is enabled), leaves the
-- interrupt context, and branches to RETIR
theorem retir_restores (q : State) (hu : q.userMode = false) (hi : q.inInterrupt = true) :
    let q' := executeJmpCsr q CsrReg.retir CmpFlag.always
    q'.register GpReg.rscratch0 = (q.special CsrReg.rscir).extractLsb' 8 8
      /\ q'.register GpReg.rscratch1 = (q.special CsrReg.rscir).extractLsb' 0 8
      /\ q'.special CsrReg.flags = (CsrFlags.dec (q.cntxt.flagsIr.setWidth 16)).enc
      /\ q'.cntxt
           = CsrCntxt.applyWrite q.cntxt { q.cntxt with ring := q.cntxt.ringIr, inIr := false }
               (CsrExtns.dec (q.special CsrReg.extns))
      /\ q'.special CsrReg.extns = q.special CsrReg.extns
      /\ q'.halted = q.halted
      /\ q'.pc = q.special CsrReg.retir := by
  have hg : (q.userMode && !CsrReg.retir.userReadable) = false := by simp [hu]
  simp only [executeJmpCsr, hg, hi, bne_self_eq_false, Bool.false_eq_true, ite_false, ite_true]
  refine And.intro ?_ (And.intro ?_ (And.intro ?_ (And.intro ?_ (And.intro ?_
    (And.intro ?_ trivial)))))
  next =>
    simp [State.writeCntxt, State.register, State.writeSpecial, State.writeFlags,
          State.writeReg, State.setCsr, State.setReg, GpReg.enc]
  next =>
    simp [State.writeCntxt, State.register, State.writeSpecial, State.writeFlags,
          State.writeReg, State.setCsr, State.setReg, GpReg.enc]
  next =>
    rw [State.special_with_pc, State.writeCntxt_other _ _ CsrReg.flags (by decide)]
    simp [State.writeReg, CsrReg.enc]
  next =>
    rw [State.cntxt_with_pc, State.writeCntxt_cntxt, State.writeFlags_cntxt,
        State.writeReg_cntxt, State.writeReg_cntxt,
        State.writeFlags_other _ CsrReg.extns _ (by decide), State.writeReg_special,
        State.writeReg_special]
  next =>
    rw [State.special_with_pc, State.writeCntxt_other _ _ CsrReg.extns (by decide),
        State.writeFlags_other _ CsrReg.extns _ (by decide), State.writeReg_special,
        State.writeReg_special]
  next =>
    simp [State.writeCntxt, State.writeSpecial, State.writeFlags, State.writeReg, State.setReg,
          State.setCsr]


-- A JMP to RETIR leaves the interrupt context
theorem retir_leaves_interrupt_context (q : State) (hu : q.userMode = false)
    (hi : q.inInterrupt = true) :
    (executeJmpCsr q CsrReg.retir CmpFlag.always).inInterrupt = false := by
  have hr := retir_restores q hu hi
  simp only [State.inInterrupt, hr.2.2.2.2.1, hr.2.2.2.1, CsrCntxt.applyWrite]
  cases (CsrExtns.dec (q.special CsrReg.extns)).interrupt <;> simp


-- Under the Privilege Extension a JMP to RETIR restores exactly the ring bit held in RingIr, which
-- is the one the interrupt displaced unless software has since overwritten it (CX-15)
theorem retir_restores_ring (q : State) (hu : q.userMode = false) (hi : q.inInterrupt = true)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = true) :
    (executeJmpCsr q CsrReg.retir CmpFlag.always).cntxt.ring = q.cntxt.ringIr := by
  simp [(retir_restores q hu hi).2.2.2.1, CsrCntxt.applyWrite, h]


-- A JMP to RETIR leaves the ring bit alone while the Privilege Extension is disabled, so the saved
-- ring bit stays in RingIr instead of reappearing in a field the extension no longer governs (S6)
theorem retir_preserves_ring_when_privilege_disabled (q : State) (hu : q.userMode = false)
    (hi : q.inInterrupt = true)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = false) :
    (executeJmpCsr q CsrReg.retir CmpFlag.always).cntxt.ring = q.cntxt.ring := by
  simp [(retir_restores q hu hi).2.2.2.1, CsrCntxt.applyWrite, h]


-- A WSR to CNTXT changes exactly the fields whose extensions are all enabled, to the value written
theorem State.writeSpecial_cntxt_fields (q : State) (v : SpecWord) :
    (q.writeSpecial CsrReg.cntxt v).cntxt
      = CsrCntxt.applyWrite q.cntxt (CsrCntxt.dec v) (CsrExtns.dec (q.special CsrReg.extns)) := by
  have hv : (CsrCntxt.dec v).enc &&& CsrReg.cntxt.writeMask = v &&& CsrReg.cntxt.writeMask := by
    rw [CsrCntxt.enc_dec]
    simp only [CsrReg.writeMask]
    bv_decide
  simp only [State.cntxt]
  rw [State.writeSpecial_cntxt, <- hv]
  exact CsrCntxt.dec_merge _ _ _


-- No WSR changes PendIr, even one naming CNTXT (CX-03)
theorem pendIr_ignores_wsr (q : State) (rs1 : GpReg) (rs2 : GpReg) (csr : CsrReg) :
    (executeWsr q rs1 rs2 csr).cntxt.pendIr = q.cntxt.pendIr := by
  simp only [executeWsr]
  split
  next => exact State.fault_pendIr _ _
  next => rw [State.next_pendIr, State.writeSpecial_pendIr]


-- Writing RingIr inside an interrupt context chooses the ring bit RETI returns in, which is how a
-- scheduler resumes a thread at a different privilege level than the one it preempted. The written
-- value has to keep InIr set and the ring bit clear, or the RETI would fault (CX-15).
theorem wsr_ringIr_chooses_return_ring (q : State) (rs1 : GpReg) (rs2 : GpReg)
    (hu : q.userMode = false) (hpc : q.pc < 0xFFF0#16)
    (hP : (CsrExtns.dec (q.special CsrReg.extns)).privilege = true)
    (hI : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = true)
    (hring : (CsrCntxt.dec (q.register rs1 ++ q.register rs2)).ring = false)
    (hinir : (CsrCntxt.dec (q.register rs1 ++ q.register rs2)).inIr = true) :
    let q1 := executeWsr q rs1 rs2 CsrReg.cntxt
    let q2 := executeJmpCsr q1 CsrReg.retir CmpFlag.always
    q2.cntxt.ring = (CsrCntxt.dec (q.register rs1 ++ q.register rs2)).ringIr := by
  have hlt : (q.writeSpecial CsrReg.cntxt (q.register rs1 ++ q.register rs2)).pc < 0xFFFE#16 := by
    rw [State.writeSpecial_pc]
    bv_decide
  have hw : executeWsr q rs1 rs2 CsrReg.cntxt
      = State.next (q.writeSpecial CsrReg.cntxt (q.register rs1 ++ q.register rs2)) := by
    simp [executeWsr, hu]
  simp only [hw]
  -- the WSR advances without faulting, so the state the RETI runs from holds the written fields
  have hex : (State.next (q.writeSpecial CsrReg.cntxt (q.register rs1 ++ q.register rs2))).special
      CsrReg.extns = q.special CsrReg.extns := by
    rw [next_special_of_lt _ CsrReg.extns hlt,
        State.writeSpecial_other q CsrReg.cntxt CsrReg.extns _ (by decide)]
  have hc : (State.next (q.writeSpecial CsrReg.cntxt (q.register rs1 ++ q.register rs2))).cntxt
      = CsrCntxt.applyWrite q.cntxt (CsrCntxt.dec (q.register rs1 ++ q.register rs2))
          (CsrExtns.dec (q.special CsrReg.extns)) := by
    simp only [State.cntxt]
    rw [next_special_of_lt _ CsrReg.cntxt hlt]
    exact State.writeSpecial_cntxt_fields q _
  have hu1 : (State.next (q.writeSpecial CsrReg.cntxt
      (q.register rs1 ++ q.register rs2))).userMode = false := by
    simp only [State.userMode, hex, hc, CsrCntxt.applyWrite, hP, hring]
    simp
  have hi1 : (State.next (q.writeSpecial CsrReg.cntxt
      (q.register rs1 ++ q.register rs2))).inInterrupt = true := by
    simp only [State.inInterrupt, hex, hc, CsrCntxt.applyWrite, hI, hinir]
    simp
  rw [retir_restores_ring _ hu1 hi1 (by rw [hex]; exact hP), hc]
  simp [CsrCntxt.applyWrite, hP, hI]


-- A JMP to RETSC from a system call context restores the ring bit from RingSc (only while the
-- Privilege Extension is enabled), leaves the context, and branches to RETSC
theorem retsc_leaves_syscall_context (q : State) (hu : q.userMode = false)
    (hs : q.inSyscall = true) (hi : q.inInterrupt = false) :
    let q' := executeJmpCsr q CsrReg.retsc CmpFlag.always
    q'.cntxt
        = CsrCntxt.applyWrite q.cntxt { q.cntxt with ring := q.cntxt.ringSc, inSc := false }
            (CsrExtns.dec (q.special CsrReg.extns))
      /\ q'.special CsrReg.extns = q.special CsrReg.extns
      /\ q'.pc = q.special CsrReg.retsc := by
  have hg : (q.userMode && !CsrReg.retsc.userReadable) = false := by simp [hu]
  have hc : (q.inSyscall && !q.inInterrupt) = true := by simp [hs, hi]
  simp only [executeJmpCsr, hg, hc, bne_self_eq_false, Bool.false_eq_true, ite_false, ite_true]
  refine And.intro ?_ (And.intro ?_ trivial)
  next => rw [State.cntxt_with_pc, State.writeCntxt_cntxt]
  next => rw [State.special_with_pc, State.writeCntxt_other _ _ CsrReg.extns (by decide)]


-- A JMP to RETSC leaves the system call context
theorem retsc_leaves_context (q : State) (hu : q.userMode = false)
    (hs : q.inSyscall = true) (hi : q.inInterrupt = false) :
    (executeJmpCsr q CsrReg.retsc CmpFlag.always).inSyscall = false := by
  have hr := retsc_leaves_syscall_context q hu hs hi
  simp only [State.inSyscall, hr.2.1, hr.1, CsrCntxt.applyWrite]
  cases (CsrExtns.dec (q.special CsrReg.extns)).syscall <;> simp


-- Under the Privilege Extension a JMP to RETSC restores exactly the ring bit held in RingSc
theorem retsc_restores_ring (q : State) (hu : q.userMode = false)
    (hs : q.inSyscall = true) (hi : q.inInterrupt = false)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = true) :
    (executeJmpCsr q CsrReg.retsc CmpFlag.always).cntxt.ring = q.cntxt.ringSc := by
  simp [(retsc_leaves_syscall_context q hu hs hi).1, CsrCntxt.applyWrite, h]


-- A JMP to RETSC leaves the ring bit alone while the Privilege Extension is disabled
theorem retsc_preserves_ring_when_privilege_disabled (q : State) (hu : q.userMode = false)
    (hs : q.inSyscall = true) (hi : q.inInterrupt = false)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).privilege = false) :
    (executeJmpCsr q CsrReg.retsc CmpFlag.always).cntxt.ring = q.cntxt.ring := by
  simp [(retsc_leaves_syscall_context q hu hs hi).1, CsrCntxt.applyWrite, h]


-- An interrupt that returns immediately restores RSCRATCH0, RSCRATCH1, FLAGS, the ring bit, and the
-- program counter, and leaves the interrupt context, so an empty interrupt handler is transparent to
-- the code it preempted. What the round trip does change is the saved state (RETIR, RSCIR, FlagsIr,
-- RingIr) and PendIr, which the entry clears (interrupt_saves_state).
theorem interrupt_transparent (q : State) (hwf : q.WF) (hv : q.intVectorReadable)
    (hI : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = true) :
    let q' := executeJmpCsr q.interrupt CsrReg.retir CmpFlag.always
    q'.register GpReg.rscratch0 = q.register GpReg.rscratch0
      /\ q'.register GpReg.rscratch1 = q.register GpReg.rscratch1
      /\ q'.special CsrReg.flags = q.special CsrReg.flags
      /\ q'.cntxt.ring = q.cntxt.ring
      /\ q'.pc = q.pc
      /\ q'.inInterrupt = false := by
  have hs := interrupt_saves_state q hv
  have hin : q.interrupt.inInterrupt = true := by
    simp only [State.inInterrupt, interrupt_extns, hs.2.2, CsrCntxt.applyWrite, hI]
    simp
  have hr := retir_restores q.interrupt (interrupt_enters_machine_mode q) hin
  have hfl : ((q.special CsrReg.flags).extractLsb' 0 4).setWidth 16 = q.special CsrReg.flags := by
    have hm := hwf.csrMasked CsrReg.flags
    simp only [CsrReg.writeMask] at hm
    bv_decide
  refine And.intro ?_ (And.intro ?_ (And.intro ?_ (And.intro ?_
    (And.intro ?_ (retir_leaves_interrupt_context _ (interrupt_enters_machine_mode q) hin)))))
  next =>
    rw [hr.1, hs.1]
    bv_decide
  next =>
    rw [hr.2.1, hs.1]
    bv_decide
  next =>
    rw [hr.2.2.1, hs.2.2]
    simp only [CsrCntxt.applyWrite, hI, ite_true]
    rw [hfl]
    exact CsrFlags.enc_dec (q.special CsrReg.flags) (hwf.csrMasked CsrReg.flags)
  next =>
    rw [hr.2.2.2.1, interrupt_extns, hs.2.2]
    simp only [CsrCntxt.applyWrite, hI]
    cases (CsrExtns.dec (q.special CsrReg.extns)).privilege <;> simp
  next =>
    rw [hr.2.2.2.2.2.2]
    exact interrupt_saves_preempted_pc q hv


-- A SYSCALL in a system call or interrupt context raises an improper system call fault, which
-- reports the raw CNTXT context bits
theorem no_nested_syscall (q : State) (rs : GpReg)
    (h : q.inSyscall = true \/ q.inInterrupt = true) :
    executeSyscall q rs = q.fault (CsrCause.improperSystemCall q.cntxt.inSc q.cntxt.inIr) := by
  cases h with
  | inl he => simp [executeSyscall, he]
  | inr he => simp [executeSyscall, he]


-- Being in an interrupt context only counts while the Interrupt Extension is enabled, so a set
-- InIr does not stop a SYSCALL while the extension is disabled (CX-17)
theorem inInterrupt_of_interrupt_disabled (q : State)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = false) : q.inInterrupt = false := by
  simp [State.inInterrupt, h]


theorem syscall_ignores_inIr_when_interrupt_disabled (q : State) (rs : GpReg)
    (hI : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = false)
    (hs : q.inSyscall = false) (hpc : q.pc < 0xFFFE#16) (hv : q.syscallVectorReadable) :
    (executeSyscall q rs).pc = q.syscallVector :=
  syscall_jumps_to_vector q rs hs (inInterrupt_of_interrupt_disabled q hI) hpc hv


-- A JMP to RETSC outside a system call context, or inside an interrupt context, raises an improper
-- return context fault
theorem retsc_improper_context (q : State) (hu : q.userMode = false)
    (h : q.inSyscall = false \/ q.inInterrupt = true) :
    executeJmpCsr q CsrReg.retsc CmpFlag.always
      = q.fault (CsrCause.improperReturnContext q.cntxt.inSc q.cntxt.inIr CsrReg.retsc) := by
  cases h with
  | inl he => simp [executeJmpCsr, hu, he]
  | inr he => simp [executeJmpCsr, hu, he]


-- A JMP to RETIR outside an interrupt context raises an improper return context fault
theorem retir_improper_context (q : State) (hu : q.userMode = false) (h : q.inInterrupt = false) :
    executeJmpCsr q CsrReg.retir CmpFlag.always
      = q.fault (CsrCause.improperReturnContext q.cntxt.inSc q.cntxt.inIr CsrReg.retir) := by
  simp [executeJmpCsr, hu, h]


-- Stepping a halted processor leaves it unchanged, so HALT is terminal and a halted processor does
-- not take interrupts
theorem halted_is_fixpoint (q : State) (h : q.halted = true) : step q = q := by
  simp [step, h]


-- A HALT halts the processor and records the halt cause with the RS register as extended status
theorem halt_sets_halted (q : State) (rs : GpReg) (hu : q.userMode = false) :
    (executeHalt q rs).halted = true
      /\ (executeHalt q rs).special CsrReg.cause
           = (CsrCause.haltInstruction (q.register rs)).enc &&& CsrReg.cause.writeMask := by
  refine And.intro ?_ ?_
  next => simp [executeHalt, hu]
  next => simp [executeHalt, hu, State.writeSpecial, State.special, State.setCsr]


/-
Interrupt masking and the PendIr latch.
-/


-- Executing an instruction never changes PendIr, so only taking an interrupt (or discarding one on
-- an unreadable vector) and the interrupt pin itself reach it
theorem decodeAndExecute_pendIr (q : State) :
    (decodeAndExecute q).cntxt.pendIr = q.cntxt.pendIr := by
  simp only [decodeAndExecute, executeHalt, executeSyscall, executeAdd, executeAdc, executeSub,
             executeSbb, executeAnd, executeOr, executeXor, executeRrc, executeSet, executeLd,
             executeSt, executeRsr, executeWsr, executeJal, executeJri, executeJmp, executeJmpCsr]
  repeat (any_goals split)
  all_goals
    simp only [State.next_pendIr, State.fault_pendIr, State.faultAt_pendIr, State.writeReg_cntxt,
               State.writeFlags_cntxt, State.writeMem_cntxt, State.writeSpecial_pendIr,
               State.writeCntxt_pendIr, State.cntxt_with_pc, State.cntxt_with_halted]


theorem execute_pendIr (q : State) : (execute q).cntxt.pendIr = q.cntxt.pendIr := by
  simp only [execute]
  split
  next => exact State.fault_pendIr q _
  next => exact decodeAndExecute_pendIr q


-- A pending interrupt which cannot be taken stays pending across a step, rather than being
-- discarded, so it is taken as soon as interrupts are unmasked (CX-06)
theorem step_preserves_pendIr_when_masked (q : State)
    (hm : (q.cntxt.pendIr && q.canInterrupt) = false) :
    (step q).cntxt.pendIr = q.cntxt.pendIr := by
  simp only [step]
  split
  next => rfl
  next =>
    rw [hm]
    exact execute_pendIr q


-- Taking an interrupt clears PendIr, whether it enters the handler or discards the interrupt on a
-- vector it cannot read
theorem interrupt_clears_pendIr (q : State) : q.interrupt.cntxt.pendIr = false := by
  cases h : q.readVector 0xFFF8 with
  | error c =>
    rw [interrupt_vector_unreadable_faults q c h, State.faultAt_pendIr, State.setPendIr_cntxt]
  | ok t => simp [(interrupt_saves_state q (intVectorReadable_of_ok q t h)).2.2]


-- An interrupt discarded on an unreadable vector cannot be taken again by the fault handler that
-- follows, so the processor does not livelock (CX-11)
theorem interrupt_vector_fault_no_livelock (q : State) :
    (q.interrupt.cntxt.pendIr && q.interrupt.canInterrupt) = false := by
  rw [interrupt_clears_pendIr]
  rfl


-- A pin edge on a halted processor, or with the Interrupt Extension disabled, is discarded (CX-12)
theorem assertPin_noop_when_halted_or_disabled (q : State)
    (h : q.halted = true \/ (CsrExtns.dec (q.special CsrReg.extns)).interrupt = false) :
    q.assertPin = q := by
  cases h with
  | inl hh => simp [State.assertPin, hh]
  | inr hi => simp [State.assertPin, hi]


-- Otherwise a pin edge sets PendIr and changes nothing else in CNTXT
theorem assertPin_sets_pendIr (q : State) (hh : q.halted = false)
    (hi : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = true) :
    q.assertPin.cntxt = { q.cntxt with pendIr := true } := by
  simp [State.assertPin, hh, hi, State.setPendIr_cntxt]


-- Clearing EnIr masks interrupts (CX-06, CX-08)
theorem enIr_clear_masks (q : State) (h : q.cntxt.enIr = false) : q.canInterrupt = false := by
  simp [State.canInterrupt, h]


-- Disabling the Interrupt Extension masks interrupts
theorem interrupt_disabled_masks (q : State)
    (h : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = false) : q.canInterrupt = false := by
  simp [State.canInterrupt, h]


-- An interrupt cannot be taken from an interrupt context
theorem no_nested_interrupt (q : State) (h : q.inInterrupt = true) : q.canInterrupt = false := by
  simp only [State.inInterrupt, Bool.and_eq_true] at h
  simp [State.canInterrupt, h.2]


-- A pending interrupt is taken at the first boundary where it is not masked, before the next
-- instruction is fetched or executed, so an instruction that would have faulted raises its fault
-- only after the interrupt returns. Since step decides this from the state it is given, an
-- instruction that unmasks interrupts is followed directly by the interrupt (CX-07).
theorem interrupt_preempts_instruction (q : State) (h : q.halted = false)
    (hp : q.cntxt.pendIr = true) (hc : q.canInterrupt = true) :
    step q = q.interrupt := by
  simp [step, h, hp, hc]


-- Reset leaves interrupts disabled, so nothing is taken until software sets EnIr (CX-01)
theorem reset_masks_interrupts (bytes : ByteArray) (extns : SpecWord) (map : MemMap) :
    (State.first bytes extns map).canInterrupt = false :=
  enIr_clear_masks _ (State.first_contexts bytes extns map).2.2.1


-- A RETI with an interrupt pending and interrupts enabled is followed directly by the next
-- interrupt, with RETIR set to the address the RETI returned to (CX-09)
theorem tail_chain_after_reti (q : State) (hu : q.userMode = false) (hi : q.inInterrupt = true)
    (hh : q.halted = false) (hp : q.cntxt.pendIr = true) (he : q.cntxt.enIr = true) :
    let q' := executeJmpCsr q CsrReg.retir CmpFlag.always
    step q' = q'.interrupt /\ q'.pc = q.special CsrReg.retir := by
  have hr := retir_restores q hu hi
  have hI : (CsrExtns.dec (q.special CsrReg.extns)).interrupt = true := by
    simp only [State.inInterrupt, Bool.and_eq_true] at hi
    exact hi.1
  refine And.intro ?_ hr.2.2.2.2.2.2
  refine interrupt_preempts_instruction _ (by rw [hr.2.2.2.2.2.1]; exact hh) ?_ ?_
  next => simp [hr.2.2.2.1, CsrCntxt.applyWrite, hp]
  next => simp [State.canInterrupt, hr.2.2.2.2.1, hr.2.2.2.1, CsrCntxt.applyWrite, hI, he]


end MisaSpec
