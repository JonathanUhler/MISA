# Implementation Plan: `CNTXT`, `RSCIR`, and Software Interrupt Masking

Branch: `change/status-and-interrupt`. The ISA manual changes (stage A) are in commits `ceb820c` and
`55fead5`, plus a short unstaged note in `_isa_extensions.qmd`: a SHOULD NOT on returning from an
interrupt through `RSR RETIR`/`JMP`. This document plans stages B through E, which bring every
implementation in the repository in line with that manual.

The manual (`docs/arch/_isa_*.qmd`) is the source of truth. If this plan and the manual disagree,
the manual wins, and the disagreement should be raised rather than silently resolved.

---

## 0. How to Use This Plan

- Section 1 lists what to read before touching any code. Do not skip it.
- Section 2 restates the new architecture in implementation-oriented form, including every
  secondary behavior change the owner has confirmed (2.8). Use it as a checklist, not as a
  replacement for the manual.
- Section 3 lists settled architectural decisions. Section 4 lists the implementation decisions
  the owner approved, each with its rationale and its consequences. All of them are to be
  implemented as written.
- Section 5 gives the design approach shared by `misa-spec` and `misa-hw`. Section 6 catalogues
  the edge cases that are easy to get wrong.
- Sections 7-10 are the per-stage task lists. Each stage ends with a verification list.
- Section 11 is a behavior catalogue (CX-01 onward). Stage D proves it at the model level where
  feasible, and stage E tests it differentially.

---

## 1. Read First

### 1.1 The ISA Manual (mandatory, in this order)

1. `docs/arch/_isa_csrreg.qmd`: the special register table and the general availability rule
   (top of file), the `CAUSE` Control Event table, `RETIR`, `RSCIR`, and all of `CNTXT` (end of
   file).
2. `docs/arch/_isa_extensions.qmd`:
   - Dynamic Hardware Extension: persistence of disabled-extension state.
   - System Call Extension: `SYSCALL`, nested system calls, the `RETS` sentinel.
   - Interrupt Extension: triggering, entry pseudo-code, masking, calling conventions, the `RETI`
     sentinel.
   - Privilege Extension: User Mode restrictions, points of privilege change.
3. `docs/arch/_isa_faults.qmd`: the fault frame rule, including its `CNTXT.PendIr` exception, and
   context preservation.
4. `docs/arch/_isa_memory.qmd`: vector table and vector read rules, including interrupt discard on
   an unreadable vector.
5. `docs/arch/_isa_reset.qmd`: reset values, and pin activity before and after reset.
6. `docs/arch/_isa_base_instructions.qmd`: the "Meaning" formalism (statement ordering), and the
   `RSR`, `WSR`, and `JMP` (special register target) fault lists.

To see exactly what changed:

```sh
git diff ceb820c~1 -- docs/arch/
```

### 1.2 The Hardware/Simulator Chapter

`docs/arch/hardware.qmd` covers:

- the `misa-spec` decisions
- the CLI and interrupt injection
- the state file format
- the `misa-hw` component ports
- the diagnostic views
- the state codes and the trap sequence

Some of it is already updated for this change: the state file keys, the `cntxt_data` ports, and the
`CORE_STATUS`/`MEMORY_STATUS` bits. The rest is assigned to stages D and E (9.7, 10.9).

### 1.3 Code Orientation per Stage

| Stage | Read before starting |
|-------|----------------------|
| B | `misa-as/src/{Grammar,Parser,ObjectFile,Encoder}.hs`, `misa-objdump/src/{Decoder,Printer}.hs`, `programs/bringup/{mputest,inttest}.S`, `programs/bringup/common/bringup.h` |
| C | `misa-cli/misa_cli/misa_db/{state,commands,callbacks,spec}.py`, `misa-cli/misa_cli/misa_spec.py`, `misa-cli/misa_cli/tools.py` |
| D | `misa-spec/MisaSpec/{CsrReg,State,Execute,Serialize}.lean`, `misa-spec/Main.lean`, `misa-spec/lakefile.toml`, then `misa-spec/MisaProof/{Wf,Privilege,Fault,Extensions,Pseudo,Vector}.lean` |
| E | `misa-hw/misa_hw/{grammar,init,csr_reg_file,decoder_unit,misa_core,tt_um_misa}.py`, `misa-hw/tests/README.md`, `misa-hw/tests/{state,spec,target,compare,generators,programs,test_interrupts,test_directed}.py` |

---

## 2. The Change at a Glance

### 2.1 Special Register Map

| Encoding | Register | Available when | User Mode |
|----------|----------|----------------|-----------|
| `0000` | reserved | never | - |
| `0001`-`0110` | `SADDR`, `RADDR`, `FLAGS`, `CAUSE`, `EXTNS`, `FAULT` | always | `SADDR`/`RADDR`/`FLAGS` read and write; the others are privileged |
| `0111` | reserved | never | - |
| `1000` | `RETSC` | S enabled | privileged |
| `1001` | `RETIR` | I enabled | privileged |
| `1010` | **`RSCIR`** (was `PRIVS`) | I enabled | privileged |
| `1011` | `MPUCF` | P enabled | privileged |
| `1100`-`1110` | reserved | never | - |
| `1111` | **`CNTXT`** (was reserved) | **any** of S, I, P enabled | **readable** (`RSR`, `JMP`); **not writable** (`WSR` is privileged) |

An instruction that names a reserved or unavailable register fails to decode with "Illegal
instruction". This applies to the `CSR` operand of `RSR`, `WSR`, and the special-register `JMP`.

### 2.2 `RSCIR`

`RSCIR` is a 16-bit register, readable and writable. It holds `(RSCRATCH0 << 8) | RSCRATCH1`, so
`RSCRATCH0` is the **high** byte. Interrupt entry writes it, and `RETI` reads it back into
`RSCRATCH0`/`RSCRATCH1`. Software writes to it survive until the `RETI`.

### 2.3 `CNTXT` Layout and Masks

| Bits | Field | Mask | Owning extension(s) | Software-writable when | Changed by the processor |
|------|-------|------|---------------------|------------------------|--------------------------|
| 0 | `Ring` | `0x0001` | P | P enabled | cleared on fault, `SYSCALL`, and interrupt entry; restored by `RETS`/`RETI` (only if P is enabled) |
| 1 | `EnIr` | `0x0002` | I | I enabled | never (0 at reset) |
| 2 | `PendIr` | `0x0004` | I | **never** | set by a pin edge (I enabled, not halted); cleared on reset, and when an interrupt is taken **or discarded** |
| 3-7 | reserved | `0x00F8` | - | never | never (reads 0) |
| 8-11 | `FlagsIr` | `0x0F00` | I | I enabled | set from `FLAGS` on interrupt entry (bit 8+i holds `FLAGS` bit i) |
| 12 | `RingIr` | `0x1000` | I **and** P | I and P enabled | set from `Ring` on interrupt entry, if P is enabled |
| 13 | `InIr` | `0x2000` | I | I enabled | set on interrupt entry, cleared by `RETI` |
| 14 | `RingSc` | `0x4000` | S **and** P | S and P enabled | set from `Ring` on `SYSCALL`, if P is enabled |
| 15 | `InSc` | `0x8000` | S | S enabled | set by `SYSCALL`, cleared by `RETS` |

```
IMPLEMENTED_MASK = 0xFF07                        -- bits that can ever be 1
WRITE_MASK(e)    = (e.P        ? 0x0001 : 0)     -- Ring
                 | (e.I        ? 0x2F02 : 0)     -- EnIr, FlagsIr, InIr
                 | (e.I && e.P ? 0x1000 : 0)     -- RingIr
                 | (e.S && e.P ? 0x4000 : 0)     -- RingSc
                 | (e.S        ? 0x8000 : 0)     -- InSc
merge(old, v, e) = (old & ~WRITE_MASK(e)) | (v & WRITE_MASK(e))
```

`PendIr` is never in `WRITE_MASK`. Reads return the stored value, with no masking on read. Item E5
explains why "unsupported fields read as zero" needs no special handling.

### 2.4 Raw Bits vs. Effective Context

- **Effective** forms:
  - "in a system call context" means `EXTNS.S && CNTXT.InSc`
  - "in an interrupt context" means `EXTNS.I && CNTXT.InIr`
  - "User Mode" means `EXTNS.P && CNTXT.Ring`

  Every **fault condition** and every **masking decision** uses the effective form.
- **Raw** bits are used in two places:
  - The `CAUSE` extended status of "Improper return context" and of "Improper system call"
    copies the raw bits: bit 0 = `CNTXT.InSc`, bit 1 = `CNTXT.InIr`.
  - The `tt_um_misa` diagnostic views show raw bits.

### 2.5 Event Semantics

Statements are in the manual's "Meaning" order, so later statements observe earlier ones.

**Reset.** All general purpose registers are `0x00`. Every special register except `EXTNS` is
`0x0000`, so `CNTXT = 0`: Machine Mode, interrupts disabled, nothing pending, no context. Pin
activity before the processor is taken out of reset is discarded. After that, which includes the
reset-vector read, edges **are latched** into `PendIr` (when I is enabled). Nothing is taken until
software sets `EnIr`.

**Pin edge** (the edge into the active state):

```
if (!halted && EXTNS.I) PendIr = 1      -- otherwise the edge is discarded
```

**Interrupt taken.** This is decided at an instruction boundary, before the next fetch:

```
ready = !halted && EXTNS.I && EnIr && !InIr && PendIr
if ready:
  vector = read 0xFFF8/0xFFF9 (Machine Mode, no MPU)
  on vector read fault:
    PendIr = 0
    take the vector-read fault; nothing else of the entry is committed
  else:
    if EXTNS.P: RingIr = Ring; Ring = 0
    FlagsIr = FLAGS[3:0]
    RSCIR   = RSCRATCH0:RSCRATCH1
    RETIR   = PC                -- the preempted instruction, NOT PC+2
    InIr    = 1
    PendIr  = 0
    PC      = vector
CAUSE and FAULT are not modified by a successful entry.
An edge during or after the entry sets PendIr again (_isa_extensions.qmd, "Clearing PendIr...").
```

**`RETI`** (`JMP ALWAYS RETIR`), legal only in an effective interrupt context:

```
if EXTNS.P: Ring = RingIr
RSCRATCH0 = RSCIR[15:8]; RSCRATCH1 = RSCIR[7:0]
FLAGS = FlagsIr
InIr = 0
PC = RETIR
```

**`SYSCALL`** (E=1) faults with "Improper system call" if the processor is in an effective system
call or interrupt context. That fault takes precedence over the link overflow and over a vector
read fault. Otherwise:

```
CAUSE = (RS << 8) | 0x01
RETSC = PC + 2              -- "Address overflow" (link) if this overflows
if EXTNS.P: RingSc = Ring; Ring = 0
InSc = 1
PC = vector(0xFFFA)         -- a vector read fault discards the whole entry
```

**`RETS`** (`JMP ALWAYS RETSC`) faults with "Improper return context" unless the processor is in an
effective system call context and not in an effective interrupt context. Otherwise:

```
if EXTNS.P: Ring = RingSc
InSc = 0
PC = RETSC
```

**Fault.**
- Sets `CAUSE`, `FAULT`, and `Ring = 0` (if P is enabled), then jumps to `0xFFFC`. If that vector
  is unreadable, the processor halts.
- Changes nothing else: not `InSc`, `InIr`, `EnIr`, `PendIr`, `RSCIR`, `RETIR`, or `RETSC`.
- The single exception is `PendIr`, which is cleared when the faulting event was an interrupt
  entry.

**`WSR CNTXT`** is privileged in User Mode. Otherwise it sets `CNTXT = merge(CNTXT, v, EXTNS)`,
which takes effect for the next instruction. A pin edge during the `WSR` must still set `PendIr`.

**`WSR EXTNS`** (Dynamic Hardware Extension) does not modify `CNTXT`. If it enables I while
`PendIr` and `EnIr` are set and `InIr` is clear, the interrupt is taken at the next boundary.

### 2.6 Timing

- A pending interrupt is evaluated at **every** instruction boundary, against the current state.
- An instruction that unmasks lets a pending interrupt be taken at the boundary right after it.
  This covers a `WSR` that sets `EnIr` or clears `InIr`, a `RETI`, and a `WSR EXTNS` that enables
  I. An instruction that masks blocks the boundary right after it.
- **Tail-chaining:** a `RETI` with `PendIr` set re-enters the handler immediately, with `RETIR`
  set to the `RETI`'s target.
- **PC overflow:**
  - The "PC overflow" raised for `PC = 0xFFFF` belongs to the *next* instruction, so the
    interrupt preempts it.
  - A **sequential increment** overflow belongs to the completed instruction, so it is taken
    first, and the interrupt preempts the fault handler's first instruction instead.

### 2.7 Primary Changes

- `CNTXT` and `RSCIR` are added, and `PRIVS` is removed.
- The automatically saved interrupt and system call state was hidden. It is now architectural: the
  `CNTXT` high byte, `RSCIR`, and `RETIR`/`RETSC`.
- Software can mask interrupts with `EnIr`.
- Pin edges latch into `PendIr` instead of being discarded while masked.
- `PendIr` is architectural, so it is serialized and compared. The old `intPending` was serialized
  too, but it was always `false` in reported states.

### 2.8 Secondary Behavior Changes (All Confirmed by the Owner)

These differ from the pre-branch manual in ways that are not implied by the primary changes alone.
All are settled. Grep the existing tests and proofs for the old behavior, because several encode
it explicitly (see the tables in 9.6 and 10.8).

| # | Old behavior | New behavior |
|---|--------------|--------------|
| S1 | Pin activity while halted was unspecified, and misa-hw latched it | A halted processor never sets `PendIr`. Halted state is frozen. |
| S2 | Interrupts could be taken from the first instruction after reset | `EnIr = 0` at reset. Edges after reset latch, so the first write that sets `EnIr` takes them immediately. |
| S3 | Edges during an interrupt context, during interrupt entry, and during `RETI` were discarded | They latch, and the interrupt is taken right after `RETI` (tail-chain). An edge during entry sets `PendIr` again rather than being absorbed. Handlers can therefore see an empty queue on re-entry. |
| S4 | No latching existed | A `PendIr` latched before the Interrupt Extension is disabled is retained, and taken when the extension is re-enabled (with `EnIr` set and `InIr` clear). Edges arriving while it is disabled are dropped. |
| S5 | Context flags applied regardless of `EXTNS` | `InSc`/`InIr` persist, but have no effect while their extension is disabled. For example, `SYSCALL` with `InIr = 1` and I disabled does not fault. |
| S6 | The manual only made the ring *restore* conditional on P; `misa-spec` saved it unconditionally | Both the save and the restore require P (and the owning extension). Enabling P inside a context restores whatever `RingIr`/`RingSc` already holds. |
| S7 | Contexts were defined by the instruction trace, so only `SYSCALL` or an interrupt could enter one, and only `RETS`/`RETI` could leave | Software may set or clear `InIr`/`InSc`. That enables nesting, a `RETI` with no prior interrupt (thread launch), and setting `InIr` as a way to mask interrupts. |
| S8 | "Software MUST NOT return via `RSR RETIR ..; JMP ..`" | Restored as a SHOULD NOT note: that sequence performs none of `RETI`'s restoration. |
| S9 | User Mode could read `PRIVS`, the ring bit only | User Mode can read all of `CNTXT` (`RSR`, and `JMP <cmp> CNTXT`, which remains legal). |
| S10 | `RETI`/`RETS` were in the SHOULD-provide pseudo-instruction list | They are documented in the extensions chapter with Usage lines, which `misa-as` supports (`toolchain.qmd`: "supports the ... Usages of the ISA chapter"). The manual gains no new sentence. |
| S11 | Context-fault `CAUSE` status reported the context flags | It reports the raw `CNTXT.InSc`/`InIr`. |
| S12 | The `MEMORY_STATUS` diagnostic bit showed effective User Mode | It shows the raw `CNTXT.Ring`. `CORE_STATUS` shows the raw `InSc`/`InIr`/`PendIr`. |
| S13 | (new) | `PendIr` is read-only to software. |
| S14 | The intro's "Other Terminology" table, which held a general "reserved" rule | Removed. Reserved CSR bits, instruction fields, and encodings each still have their own rule. |
| S15 | A `WSR PRIVS` inside a context was overwritten by the return, and the saved slots were hidden | Writes to `RingIr`/`RingSc`/`RSCIR`/`FlagsIr`/`RETIR`/`RETSC` decide what the return restores. A write to `Ring` itself is still overwritten by the return. |

---

## 3. Settled Decisions (Do Not Relitigate)

1. Everything in 2.8.
2. Fields of disabled extensions have no effect, and the processor does not modify them.
3. `misa-hw` keeps **one CSR write port and one CSR read port**. This is an existing core design
   decision, made to save write-port area on TinyTapeout.
4. **Old state files are not supported.** No code should detect, migrate, or reject pre-change
   state files, and no tool needs to read them. Removed keys are simply no longer read or written.
5. Updating the `hardware.qmd` trap-sequence and core text is deferred to stage E (10.9).
6. The implementation decisions in section 4 (4.1-4.5).

---

## 4. Implementation Decisions (Approved)

The owner approved these five decisions. Implement them as written. Each subsection gives the
decision, why it was made, and what it implies for the stages.

### 4.1 Stage Order: B, then D.1-D.5, then C, then D.6-D.7, then E

**Decision.** Run the stages in this order:

1. B
2. D.1-D.5 (model, driver, serializer)
3. C
4. D.6-D.7 (proofs, docs)
5. E

**Why.** `misa-db`'s state model (`misa_cli/misa_db/state.py`) is the state-file format that
`misa-spec` writes and reads, so changing either one alone breaks `misa-db`. `misa-cli` has no
other CSR-name surface besides the `interrupt` command.

**Consequences:**

- **Between D.5 and D.6, `lake build` fails.** `misa-spec/lakefile.toml` lists `MisaProof` in
  `defaultTargets`, so `make build` and `make install` (both of which call `lake build`) fail too.
  Build the executable alone with `cd misa-spec && lake build misa-spec-exe`.
- **Each consumer must find that binary:**
  - `misa-db` runs `misa-spec-exe` from `PATH` (`misa_cli/tools.py`). Put
    `misa-spec/.lake/build/bin` first on `PATH`, or copy the binary into `install/`.
  - `misa-hw`'s `tests/spec.py` prefers `$MISA_SPEC_EXE`, then `PATH`, then `install/`, then
    `.lake/build/bin`. Set `MISA_SPEC_EXE` explicitly, so a stale binary earlier in that order
    cannot silently become the oracle.

### 4.2 A Scheduled Pin Assertion at k Is Visible in Reported State k

**Decision.** Apply the assertion for index k to state k *before* state k is reported.

- The run is defined by `q_0 = pin(0, start)` and `q_{k+1} = pin(k+1, step q_k)`.
- `pin(k, q)` is `q.assertPin` when `k` is in the schedule, and `q` otherwise.
- `assertPin` does nothing on a halted state or with I disabled.
- `pin(0, ...)` is applied even when the step limit is 0. `misa-db` relies on that, because
  `qi <state> 0 0` is its "assert the pin now".

**Why.** Today `-i k` sets `intPending` on state k *inside* `step` (`fireAt ints k q` in
`Main.lean`), so the printed state k never shows it. `PendIr` is now architectural and **stays
set** while masked. The hardware latches an edge raised during transition k-1 before boundary k, so
the hardware's state k has `PendIr = 1`. Applying the assertion before reporting keeps the
documented meaning (an assertion at k models an edge during transition k-1, before transition k is
taken), and makes `PendIr` comparable at every boundary.

**Consequences:**
- `misa-hw`'s `BOUNDARY_IGNORED` exemption is removed (10.7).
- The halting transition (4.3) and mid-instruction `CNTXT` reads (4.5) need the rules below.
- The `hardware.qmd` "Interrupt Injection" text is updated in D.7.

### 4.3 Pin Edges and Halting: Gate `HALTED` Only, and Ban Edges in Halting Transitions

**Decision.** There are two rules.

1. `misa-hw` never sets `pend_ir` while the FSM is in `HALTED`. The manual requires this. Today the
   hardware does latch in `HALTED` (`misa_core.py`, `elaborate_interrupt_sampling`), and the
   existing INT-09 test asserts that it does, so INT-09 is rewritten (10.8).
2. No hardware gating is added for the halting transition itself. Test generators never schedule
   an edge whose landing transition halts. One design-only test documents what the hardware does
   in that case: `PendIr = 1` in the halted state, no vector read, and no handler entry. That test
   is excluded from oracle comparison, and records why.

**Why.** The oracle cannot express an edge during the instruction that halts, because no state
follows the halt for `pin` to apply to. The hardware does latch such an edge: with the canonical
pulse (`after = 0`), `int_edge` fires during the `HALT`'s `DECODE` cycle, or during `FETCH_HI`
under memory latency. Gating extra FSM states would not cover those cycles. Software cannot observe
`PendIr` on a halted processor, so there is nothing architectural to align.

### 4.4 Hardware Structure: `PendIr` Is a Core Flop, and `CNTXT` Has One Masked Write Port

**Decision (Option A).**
- `PendIr` is a flop owned by `MisaCore`'s interrupt sampler. It is never stored in `CsrRegFile`.
- Every `CNTXT` write, whether from software or the processor, goes through the single CSR write
  port as the masked merge in 2.3.
- Interrupt entry needs three CSR writes (`RETIR`, `RSCIR`, `CNTXT`) and `RETI` needs two
  (`FLAGS`, `CNTXT`). They are spread over existing states (10.5), so no new FSM state is added.

**Why.**
- It keeps the existing single-write-port design (section 3, decision 3).
- Software writes ignore bit 2, so a pin edge can never conflict with a `WSR CNTXT`. The manual's
  "an edge during a `WSR` to `CNTXT` MUST still set `PendIr`" is met without arbitration.

**Rejected alternative (Option B).** `CsrRegFile` would own all of `CNTXT`, including `PendIr`,
with dedicated event inputs (`pend_set`, `int_enter`, `int_return`, `sc_enter`, `sc_return`,
`ring_clear`). That avoids sequencing extra writes, but it adds a second, field-level write path to
the register file, and it needs arbitration between `WSR CNTXT` and same-cycle events.

### 4.5 `CNTXT` Reads Return `PendIr` as of the Instruction's Boundary

**Decision.** `misa-hw` keeps a 1-bit **boundary snapshot** of `pend_ir`, captured on the
`boundary_passed` cycle. The snapshot drives bit 2 of `read_data`. The interrupt decision,
`CORE_STATUS`, and harness sampling keep using the live flop.

**Why.** With 4.2, the oracle attributes an edge raised during transition k to state k+1. So an
`RSR CNTXT` in transition k reads the `PendIr` of state k.

The hardware reads `CNTXT` partway through the instruction. With zero memory latency, the timing
is:

| Cycle | Event |
|-------|-------|
| `b` | the boundary pulse; the harness raises the pin |
| `b+2` | `DECODE` |
| `b+3` | `PendIr` becomes visible; `EXECUTE_RSR_HI`; `EXECUTE_JMP_CSR` reads `read_data` |
| `b+4` | `EXECUTE_RSR_LO` reads the low byte, which holds `PendIr` |

So the hardware reads `PendIr = 1` where the oracle reads 0, and the destination registers or the
PC diverge. This affects CX-20, CX-21, and CX-25, and any generated program that reads `CNTXT`,
because `readable_csrs()` in `tests/generators.py` includes it.

With the snapshot, an `RSR` returns `PendIr` as of its own boundary. That conforms to the manual,
which does not say when during an instruction the read happens, and it matches the oracle exactly.

**Rejected alternative.** A generator ban on edges landing in any transition that reads `CNTXT`.
That is cheaper in area, but leaves a permanent restriction on every test author.

---

## 5. Cross-Cutting Design Guidance

### 5.1 One Masked `CNTXT` Write Covers the `WSR` Rules and the Pseudo-Code Guards

Every processor-driven `CNTXT` update touches only fields whose extensions are enabled at that
moment:

- Interrupt entry and `RETI` only happen with I enabled. They touch `FlagsIr`/`InIr` (I) and
  `Ring`/`RingIr` (under the `EXTNS.P` guard).
- `SYSCALL` and `RETS` only happen with S enabled. They touch `InSc` (S) and `Ring`/`RingSc`
  (under the `EXTNS.P` guard).
- A fault clears `Ring` under the `EXTNS.P` guard.

So `merge(old, new, EXTNS)` from 2.3 gives exactly the manual's behavior whether the writer is
`WSR` or the processor. The `If (Special[EXTNS.P] == 0b1)` guards in the pseudo-code come from the
mask for free: write the unguarded new value through the merge, and a ring update with P disabled
does nothing.

Implement **one** `CNTXT` write helper and route every `CNTXT` write through it, with no per-site
guards:

- in `misa-spec`, `State.writeSpecial .cntxt`
- in `misa-hw`, the `CsrRegFile` write path

`PendIr` gets its own path (5.2), because it is not in `WRITE_MASK` but the processor must still
clear it.

Add one proof (stage D) and one unit test (stage E) for this property: a write through the helper
never changes a field of a disabled extension, never changes `PendIr`, and never sets a reserved
bit.

### 5.2 `PendIr`'s Own Path

**`misa-spec`:**
- `State.setPendIr : Bool -> State` writes bit 2 raw, unmasked.
- `State.assertPin` applies the halted/I guard and then calls `setPendIr true`.
- Interrupt entry, and the interrupt-vector fault, call `setPendIr false`.
- Nothing else touches bit 2.

**`misa-hw` (Option A):**
- **Set:** `int_edge`, I enabled, and the FSM not in `HALTED`.
- **Clear:** exactly the cycles where the FSM assigns `vector_sel = INTERRUPT` and moves to
  `VECTOR_LO`. `elaborate_fetch_lo` has **two** such points:
  - the first cycle, with `~fetch_busy`
  - after a completed fetch, at `mem_ready`

  Do not clear on the raw `take` signal. It is true in every cycle an interrupt is pending and
  unmasked, including fetch wait cycles that then fall through to executing the instruction, so
  clearing on it loses the interrupt under memory latency.
- **Set wins** over clear in the same cycle. This is required, not merely a safe choice: the
  manual says an edge during or after the entry MUST set `PendIr` again (`_isa_extensions.qmd`,
  "Clearing `PendIr` when an interrupt is taken..."). It is also needed for oracle alignment.
- **Boundary snapshot** (4.5): `pend_ir_seen` is captured on the `boundary_passed` cycle and drives
  bit 2 of `CsrRegFile.read_data`.

### 5.3 Who Uses Raw Bits and Who Uses Effective Context

| Consumer | Uses |
|----------|------|
| `SYSCALL` "Improper system call" condition | effective `inSc`, effective `inIr` |
| `RETS` "Improper return context" condition | effective `inSc`, effective `inIr` |
| `RETI` "Improper return context" condition | effective `inIr` (equal to raw, because `RETIR` only decodes with I enabled) |
| `CAUSE` extended status of both faults | **raw** `CNTXT.InSc`, `CNTXT.InIr` |
| Interrupt masking | `EXTNS.I && EnIr && !InIr` (I is enabled here, so raw `InIr` equals effective) |
| User Mode (privilege checks, MPU) | `EXTNS.P && Ring` |
| `CORE_STATUS`, `MEMORY_STATUS` diagnostic bits | **raw** (`PendIr` from the live flop) |

---

## 6. Delicate Areas and Edge Cases

Each item names the stages it affects.

- **E1. `PendIr` is never written by software.** (D, E) Not even by the `RSR`/`AND`/`WSR`
  read-modify-write sequence. A unit test writes `0xFFFF` and `0x0000` with `PendIr` both clear
  and set, and checks that bit 2 is unchanged.
- **E2. Where `PendIr` is cleared.** (D, E) In the hardware, it is cleared at the two take points
  in 5.2, not in `TRAP_ENTER`:
  - A failed vector read never reaches `TRAP_ENTER`, but it must still clear `PendIr`. Otherwise
    the fault handler is re-interrupted, and the vector faults again, forever.
  - An edge during `VECTOR_LO`/`VECTOR_HI` must set `PendIr` *again*.
- **E3. Interrupt-vector fault frame.** (D, E) On a failed interrupt-vector read:
  - `PendIr` is cleared.
  - `RETIR`, `RSCIR`, `FlagsIr`, `RingIr`, and `InIr` are unchanged.
  - `CAUSE` and `FAULT = 0xFFF8` are set, and `Ring = 0` (if P is enabled).
  - The fault handler runs outside an interrupt context, with `EnIr` unchanged.
- **E4. Raw vs. effective.** (D, E) See 5.3. The most likely bugs are using raw `InIr` in the
  `SYSCALL`/`RETS` checks, and using effective bits in the `CAUSE` status.
- **E5. "Unsupported" fields need no special handling.** (D, E) Both implementations support all
  four extensions. With D off, the enabled set is fixed. The fields of a never-enabled extension
  start at 0, ignore writes, and are never touched by the processor, so they always read 0. That
  is indistinguishable from "unsupported reads as zero". Do not add a "supported" concept, and do
  not mask on read. Only a hand-made state file or `CoreInit` can break this, and that is invalid
  input. Generators must not produce one (10.7).
- **E6. Toggling P inside a context.** (D, E) Both directions are covered by S6:
  - With P disabled at entry, `RingIr` is not saved. Enabling P inside the handler then makes
    `RETI` restore a stale `RingIr`.
  - With P enabled at entry, disabling it inside the handler makes `RETI` not restore `Ring`.

  Neither case is a bug, so do not "fix" either.
- **E7. `RETIR = PC`.** (D, E) This is the preempted instruction. Both implementations already do
  this. Do not "align" it with `RETSC = PC + 2`.
- **E8. PC overflow vs. interrupt.** (D, E)
  - `PC = 0xFFFF` is checked *after* the interrupt decision (`execute` in `misa-spec`, `FETCH_LO`
    ordering in `misa-hw`). Both are already correct.
  - A sequential-increment overflow (`State.next` in `misa-spec`, `advance` in `misa-hw`) is
    raised inside the completing instruction's transition.
  - Keep both. See also CX-30.
- **E9. No extra latency on mask changes.** (D, E) There is no shadow cycle after a `WSR` that sets
  `EnIr`, and no grace period after one that clears it. `misa-spec` gets this for free. `misa-hw`
  must use the `CNTXT` value from the previous cycle's sync write at the next `FETCH_LO`. Test both
  directions.
- **E10. Tail-chaining.** (D, E) After a `RETI` with `PendIr` set, the next transition is the
  interrupt entry. `RETIR` equals the `RETI` target, and `RSCIR`/`FlagsIr` are taken from the
  just-restored values.
- **E11. Halting.** (D, E) See 4.3. In `misa-spec`, `assertPin` on a halted state does nothing. In
  `misa-hw`, the set is gated in `HALTED`, so `PendIr` must not change during the linger cycles the
  harness samples.
- **E12. Restoring `FLAGS` refreshes derived state.** (D, E)
  - In `misa-spec`, `RETI` goes through `State.writeFlags`, which keeps the cached `check` in sync
    (`WF.checkSync`). Today's code does this; preserve it.
  - In `misa-hw`, `FLAGS` is written through the CSR port.
- **E13. Compute new `CNTXT` values from the old value.** (D, E) Entry sets `RingIr` from `Ring`
  *before* clearing `Ring`. When one merged write produces the whole new word, take every input
  field from the pre-write value (`cntxt_data`).
- **E14. `RSCIR` byte order and read-port pressure.** (E) `RSCRATCH0` is the high byte. `RETI`
  needs `RETIR` and both bytes of `RSCIR` through one read port, so 10.5 sequences them over three
  states.
- **E15. Reset disables interrupts.** (B, D, E) Any program or test that expects an interrupt to be
  taken must first set `EnIr`, with `WSR CNTXT` or with `CoreInit`/state injection.
  - `inttest` has to set it.
  - The `inttest` edge windows in `tests/test_interrupts.py` (`INTTEST_EARLY = (0, 1, 2)` and
    `INTTEST_ERASED = (3, 4, 5)`) both change meaning: those edges now latch until `EnIr` is set,
    so they become `INTTEST_SUCCESS`.
  - The handler then lands right after the enabling `WSR`, not at the scheduled step.
- **E16. User Mode access to `CNTXT`.** (B, D, E)
  - `RSR CNTXT` and `JMP <cmp> CNTXT` are allowed in User Mode.
  - `WSR CNTXT` raises "Privileged instruction".
  - `RSCIR` is privileged for all three.
- **E17. Oracle/hardware `PendIr` alignment at boundaries.** (D, E) The harness raises the pin on
  the boundary cycle `b` itself (`IntPulse(step - 1)`, with `after = 0`, in `tests/target.py`).
  `pend_ir` is visible at `b + 3`, after the 2-flip-flop synchronizer and the edge detector. The
  shortest transition is 4 cycles. That margin must stay positive for every transition at every
  latency setting. Re-check it after the 10.5 changes, and if it ever fails, adjust `IntPulse`
  anchoring rather than the core.
- **E18. `EXTNS` vs. a concurrent edge.** (E) The hardware gates the `PendIr` set on `extns_data`
  in the cycle the synchronized edge appears. The oracle gates on `EXTNS` in state k. An edge
  landing in the same transition as a `WSR EXTNS` that toggles I is therefore ambiguous.
  Generators must avoid that combination. The existing INT-08 cases already separate them; keep it
  that way.
- **E19. Interrupts inside a system call context are allowed.** (D, E) Masking ignores `InSc`.
  `RETS` and `SYSCALL` inside an interrupt context both fault.
- **E20. `EXTNS` writes leave `CNTXT` alone.** (D, E) Re-enabling I with `PendIr` held, `EnIr` set,
  and `InIr` clear takes the interrupt at the boundary right after the `WSR EXTNS`.
- **E21. Reading `PendIr` mid-instruction.** (E) See 4.5. Bit 2 of `read_data` must come from the
  boundary snapshot, never from the live flop. If it comes from the live flop, any transition that
  reads `CNTXT` while an edge lands diverges from the oracle. CX-32 tests this.
- **E22. Reserved identifiers in `misa-as`.** (B)
  - `cntxt` and `rscir` become reserved **operand** names only when their extensions are enabled
    (any of S/I/P for `cntxt`, I for `rscir`).
  - A **label** named `cntxt` or `rscir` is rejected under *every* extension set, because labels
    use `parseNeverReservedIdentifier` (`Parser.hs`).
  - `privs` stops being reserved, so a stale `WSR PRIVS ..` becomes a parse error ("special
    register" expected).

---

## 7. Stage B: Toolchain (`misa-as`, `misa-objdump`, Bringup Programs)

`misa-objdump` depends on `misa-as`'s `Grammar` module (`misa-objdump/package.yaml`), so there is
one `CsrReg` definition for both tools.

### 7.1 `misa-as/src/Grammar.hs`

- In `data CsrReg`, replace `PRIVS` with `RSCIR`, grouped under the interrupt extension after
  `RETIR`. Add `CNTXT`, with a comment that it belongs to S, I, *or* P. Users type the constructor
  name, and `misa-objdump` prints it, through `show` and lower-casing.

### 7.2 `misa-as/src/Parser.hs`

- Replace `extnForCsr :: CsrReg -> Maybe Extn` with `extnsForCsr :: CsrReg -> [Extn]`. The empty
  list means "core"; a non-empty list means "available if **any** is enabled".

  | Register | Extensions |
  |----------|------------|
  | `RETSC` | `[SystemCallExtn]` |
  | `RETIR`, `RSCIR` | `[InterruptExtn]` |
  | `MPUCF` | `[PrivilegeExtn]` |
  | `CNTXT` | `[SystemCallExtn, InterruptExtn, PrivilegeExtn]` |

- `reservedCsrRegs` keeps `c` when `null es || any (`elem` extns) es`.
- Optional, for consistency: give `extnForOp` the same list treatment.

### 7.3 `misa-as/src/ObjectFile.hs`

- In `fromCsr`, map `RSCIR -> 0xA` and `CNTXT -> 0xF`, and delete `PRIVS`.

### 7.4 `misa-objdump/src/Decoder.hs`

- In `toCsr`, map `0xA -> Just RSCIR` and `0xF -> Just CNTXT`. `0x0`, `0x7`, and `0xC`-`0xE` stay
  `Nothing`.
- `Printer.hs` prints with `show`, so no change is needed. `RetsInst` and `RetiInst` are unchanged.

### 7.5 Bringup Programs (`programs/`)

- `programs/bringup/common/bringup.h`: add `CNTXT` field macros with the masks from 2.3
  (`CNTXT_RING 0x0001`, `CNTXT_EN_IR 0x0002`, ...). Keep `USER_MODE 0x0001`, which is now a `CNTXT`
  value with only `Ring` set.
- `programs/bringup/mputest.S`: replace the four `WSR PRIVS RAB` with `WSR CNTXT RAB`.
  - Writing `0x0001` replaces all of `CNTXT`. That is fine here, because the program runs in
    Machine Mode with no context and no interrupts.
  - Say so in a comment, so the pattern is not copied into code with live contexts or enabled
    interrupts.
- `programs/bringup/inttest.S`: enable interrupts (`SET2 RAB CNTXT_EN_IR`, then `WSR CNTXT RAB`)
  after `SADDR` is set and after `Int_Count` is cleared. With that ordering, the program reaches
  `INTTEST_SUCCESS` for an edge at any step before its loop ends (E15).
- `programs/demos/common/handlers.S` needs no change (`RETI`/`RETS`).
- Rebuild with `make -C programs/bringup` and `make -C programs/demos`. `bin/*.g` is generated.

**Expected temporary breakage (record it; do not work around it):**

- Until stage D, `misa-spec` treats encoding `1111` as reserved, so `mputest` and `inttest` fault
  on the oracle. Until stage E, the same is true of `misa-hw`.
- From B until E, `misa-hw`'s `test_programs.py` fails.
- From B until E, `test_interrupts.py`'s `test_inttest_reports_what_the_pin_gave_it` and
  `test_inttest_runs_in_lockstep_with_the_pin_driven` fail.
- From D until E, most of the `misa-hw` differential suite is expected to fail, because the oracle
  has the new semantics and the design does not.

### 7.6 Docs

- `docs/arch/toolchain.qmd` names no special registers and needs no change.

### 7.7 Verification

1. `stack build --work-dir build` from the repo root.
2. Acceptance table: for each CSR name and each of the 16 extension sets, assemble `RSR <csr> RA
   RB`. It must be accepted iff the register is available (2.1).
   - `cntxt` is accepted under `-e syscall`, `-e privilege`, or `-e interrupt` alone, and rejected
     with no extensions.
   - `rscir` needs `interrupt`.
   - `privs` is rejected everywhere.
3. Round trip: assemble one `RSR`/`WSR`/`JMP ALWAYS` per available CSR, run `misa-objdump` on it,
   and check that the names come back, with `RSCIR` at nibble `A` and `CNTXT` at nibble `F`.
4. A label named `privs` now assembles. A label named `cntxt` or `rscir` is rejected under every
   extension set (E22).
5. All bringup and demo programs assemble.

---

## 8. Stage C: `misa-cli` / `misa-db`

Read 4.1 first. This stage depends on the serializer from D.5, and old state files are not
supported (section 3, decision 4).

### 8.1 `misa_cli/misa_db/state.py`

- `StateSpecial`:
  - Remove `privs`.
  - Add `rscir` and `cntxt`, both `StateTypes.integer(0x0000, 0xFFFF)`.
  - Keep `misa-spec`'s `CsrReg.all` order for readability: `saddr`, `raddr`, `flags`, `cause`,
    `extns`, `fault`, `retsc`, `retir`, `rscir`, `mpucf`, `cntxt`. The order is cosmetic, because
    `misa-spec` parses specials by key.
  - Do not validate reserved `cntxt` bits. `misa-spec` masks them silently on load.
- `State`: set `SCALAR_FIELDS = ("halted", "pc")`, and delete the other seven scalar `Checked`
  fields. No compatibility handling.

### 8.2 The `interrupt` Command (`commands.py`, `callbacks.py`, `spec.py`)

- **New meaning:** assert the interrupt pin now. The manual's rules apply. The command does nothing
  when the processor is halted or I is disabled, and otherwise sets `CNTXT.PendIr`. Whether the
  interrupt is then *taken* depends on `EnIr`/`InIr` at the next step.
- **Implementation:** do not reimplement the rule in Python. Run `qi <state> 0 0` immediately
  (4.2), load the resulting state, and report the outcome:
  - "pending" if `PendIr` is now 1
  - otherwise, "the pin edge had no effect (the processor is halted or the Interrupt Extension is
    disabled)"

  Do not try to say which of the two. That would re-derive the rule. Because the state is updated
  immediately, no shell flag has to survive later `Spec.resume` relaunches.
- Update `long_desc`. It must no longer say "equivalent to `set intPending true`". Mention that
  `set special.cntxt ...` can force bits directly as a debugger override, bypassing the pin rules.

### 8.3 `misa_cli/misa_spec.py`

- The help text still describes "Shadow state (in a syscall, in an interrupt, saved interrupt
  registers)". Replace it with the `CNTXT`/`RSCIR` description, and update the `-i` wording to the
  4.2 visibility rule.

### 8.4 Nice to Have

- `info registers` could decode `CNTXT` into its fields.

### 8.5 Conventions

Follow the repo's Python style:
- annotate every global, argument, return value, and local
- use `ClassVar` for constants
- use `StrEnum` for string sets

### 8.6 Verification

- Run pylint and mypy (both in `misa-cli/venv`) over `misa_cli/`.
- With the D.5 binary on `PATH`, run `misa-db` on `inttest.bin` with all extensions:
  - Step past the `EnIr` write, then run `interrupt`. The next step enters the handler.
  - Run `interrupt` before `EnIr` is set. `PendIr` shows 1, and the interrupt is taken right after
    the `WSR`.
  - Run `interrupt` on a halted state. It reports no effect.

---

## 9. Stage D: `misa-spec` (Lean Model, Driver, Serializer, Proofs)

**Building:**
- Run `lake build` from `misa-spec/`. Between D.5 and D.6, use `lake build misa-spec-exe` instead
  (4.1).
- If the sandbox has no toolchain, install elan with
  `curl -sSfL https://elan.lean-lang.org/elan-init.sh | sh -s -- -y --default-toolchain none`, then
  `export PATH="$HOME/.elan/bin:$PATH"`.
- Incremental proof rebuilds take seconds, so iterate against the compiler.

**Lean conventions in this repo:**
- ASCII notation only (`forall`, `Exists`, `/\`, `\/`, `->`, `Ne`).
- No Mathlib, so no `rcases`, `obtain`, or `rintro`.
- `bv_decide` is available. `decide` over 256+ element lists needs a raised `maxRecDepth`.
- Two sibling `MisaProof` modules that both case on `GpReg` (for example `Alu` and `Fault`) cannot
  both be imported by a third module. The library root `MisaProof.lean` imports nothing.
- `simp` lemmas that compare two different registers need `CsrReg.enc`/`GpReg.enc`.

### 9.1 D.1: `MisaSpec/CsrReg.lean`

- In `inductive CsrReg`, replace `privs` with `rscir` and add `cntxt`. Update:
  - `all`, in this order: `saddr`, `raddr`, `flags`, `cause`, `extns`, `fault`, `retsc`, `retir`,
    `rscir`, `mpucf`, `cntxt`
  - `enc`: `rscir = 0b1010`, `cntxt = 0b1111`
  - `name`: `"rscir"`, `"cntxt"`
- `availableUnder`: `rscir => extns.interrupt`, and
  `cntxt => extns.syscall || extns.interrupt || extns.privilege`.
- `writeMask`: `rscir => 0xFFFF` and `cntxt => 0xFF07`. Document that for `cntxt` this is the
  **implemented-bits** mask, used by `WF.csrMasked` and by deserialization. It is *not* the
  software write mask.
- `userReadable`: `saddr`, `raddr`, `flags`, `cntxt`. `userWritable` is unchanged.
- Add a `CsrCntxt` structure, mirroring `CsrFlags`/`CsrExtns`, with fields `ring`, `enIr`,
  `pendIr`, `flagsIr : BitVec 4`, `ringIr`, `inIr`, `ringSc`, and `inSc`. Give it `enc`/`dec`
  using the bit positions in 2.3.
- Add `CsrCntxt.writeMask (e : CsrExtns) : SpecWord`, which is `WRITE_MASK` from 2.3.
- In `CsrCause.improperReturnContext`/`improperSystemCall`, rename the parameters to `inSc inIr`,
  and document that callers pass **raw** bits.

### 9.2 D.2: `MisaSpec/State.lean`

- Remove the fields `inSyscall`, `inInterrupt`, `intPending`, `intRscratch`, `intFlags`,
  `syscallPrivs`, and `intPrivs`.
- Add `State.cntxt (q) : CsrCntxt := CsrCntxt.dec (q.special .cntxt)`.
- Add `State.inSyscall`, `inInterrupt`, and `userMode` as derived Bool definitions, using the
  effective forms in 2.4. Keeping these names minimizes proof churn.
- `writeSpecial .cntxt v` performs the merge in 2.3, after the static mask. This single helper
  serves `WSR` and every internal update (5.1).
- Add `State.setPendIr (b : Bool)`, which writes bit 2 raw.
- Add `State.assertPin`: `if q.halted || !extns.interrupt then q else q.setPendIr true`.
- Delete `privsUpdate`; the merge subsumes it.
- `faultAt`: write `cntxt` with `ring := false` through the merge, in both the `.ok` branch and the
  `.error` (halt) branch, as today.
- `canInterrupt`: `extns.interrupt && cntxt.enIr && !cntxt.inIr`.
- `State.interrupt`, success branch:
  - one merged `cntxt` write, computed from the **old** `cntxt` (E13): `ringIr := ring`,
    `ring := false`, `flagsIr := FLAGS[3:0]`, `inIr := true`
  - `setPendIr false`
  - `RSCIR := rscratch0 ++ rscratch1`
  - `RETIR := q.pc`
  - `pc := target`
- `State.interrupt`, error branch: `(q.setPendIr false).faultAt c 0xFFF8`.
- `State.init`: only drop the deleted fields. The CSR table already starts at zero.

### 9.3 D.3: `MisaSpec/Execute.lean`

- **`executeSyscall`:**
  - The condition uses effective `inSyscall || inInterrupt`. The `CAUSE` status uses the raw
    `cntxt.inSc`/`cntxt.inIr`.
  - On success, write `CAUSE` and `RETSC`, then one merged `cntxt` write (`ringSc := ring`,
    `ring := false`, `inSc := true`), then `pc`.
  - Keep the vector read *before* any write, as today.
- **`executeJmpCsr .retsc`:**
  - The condition is effective `inSyscall && !inInterrupt`, with raw status bits on fault.
  - On success, do a merged write (`ring := ringSc`, `inSc := false`) and set `pc := RETSC`.
- **`executeJmpCsr .retir`:**
  - The condition is effective `inInterrupt`.
  - On success:
    - write `rscratch0`/`rscratch1` from `RSCIR`
    - call `writeFlags (CsrFlags.dec flagsIr)` (E12)
    - do a merged write (`ring := ringIr`, `inIr := false`)
    - set `pc := RETIR`
- **`step`:** `if halted then q else if q.cntxt.pendIr && q.canInterrupt then q.interrupt else
  execute q`. **Remove** the `{ q with intPending := false }`, because the latch persists.

### 9.4 D.4: `Main.lean` and the Shared Run Loop

- Move pin application into `MisaSpec`, for example as a `State.applyPin ints k q` that calls
  `assertPin` when `k` is in `ints`. Use it in both `Main.lean` and `MisaProof/Vector.lean`'s
  `State.runN`. Today `runN` both sets *and clears* the flag (`{ q with intPending := pin 0 }`); the
  shared helper only sets.
- Implement the 4.2 rule consistently in `runSteps`, `runUntilHalt`, `traceFrom`, and `runJobs`:
  - Assertion 0 is applied to the starting state before anything is reported, including when the
    limit is 0.
  - Assertion k+1 is applied to the result of step k.
- `runUntilHalt` has no step cap. That is unchanged, but note it for test authors.

### 9.5 D.5: `MisaSpec/Serialize.lean`

- `scalarLines` writes only `halted` and `pc`. `specialLines` picks up `rscir` and `cntxt` from
  `CsrReg.all` automatically.
- `deserialize`: delete the seven scalar reads. Unknown keys are already ignored, and no
  compatibility handling is wanted.
- Specials are masked with `writeMask`, which keeps reserved `CNTXT` bits at 0.

### 9.6 D.6: `MisaProof/` Re-Targeting

**Work in import-dependency order:**

1. `Basic`
2. `Encoding`
3. `Table`
4. `Wf`
5. `Alu`, `Extensions`, `Fault` (each imports `Wf`)
6. `MultiByte` (imports `Alu`)
7. `Pseudo`, `Vector` (each imports `Fault`)
8. `Privilege`, `MemMap` (each imports `Vector`)
9. `Mpu` (imports `MemMap`)
10. `Access` (imports `Mpu`)

Rough counts of affected names per file: Privilege 224, Wf 33, Fault 18, Pseudo 17, Encoding 11,
Extensions 10, Vector 5, and the rest 2 or fewer.

**Mechanical updates:**

- **`Encoding`:**
  - `CsrReg.enc_inj`/`dec_enc`/`enc_dec` rebuild by `decide`.
  - `CsrReg.dec_eq_none_iff` now lists the reserved set `{0, 7, 12, 13, 14}`.
  - `improperReturnContext_status`/`improperSystemCall_status` take raw bits.
- **`Extensions`:** `availableUnder_table`, `csr_availableUnder_monotone` (still true, because
  "any of" is monotone), and `core_decode_no_extension_csr` (`cntxt` is unavailable with no
  extensions).
- **`MemMap`, `Vector`, `Access`, `Basic`:** follow the `userMode`/`interrupt` definition changes.
  `State.runN` uses the shared pin helper (D.4).
- **`Wf`:**
  - `csrMasked` holds with the `0xFF07` implemented mask. Check `writeSpecial_wf` for the `cntxt`
    merge, along with `interrupt_wf`, `deserialize_wf`, and `first_contexts`. After
    `State.first`, `CNTXT = 0`; a reset-vector fault only clears `Ring`, which is already 0.
  - **Retarget** the `*_int_frame` lemmas (`writeReg_int_frame`, `writeSpecial_int_frame`,
    `faultAt_int_frame`, `fault_int_frame`, `next_int_frame`) as frame lemmas over the `cntxt`
    fields and `rscir`. Do not delete them; the replacement frame theorems below need them.
- **`Pseudo`:**
  - Add `Ne csr CsrReg.cntxt` hypotheses to `wsr_joins_registers`/`wsr_rsr_roundtrip`, as is
    already done for `extns`.
  - Give `CNTXT` its own round-trip lemma using `WRITE_MASK`.
  - In `wsr_preserves_userMode` (a Machine-Mode `WSR`), retarget the hypothesis
    `hp : Ne csr CsrReg.privs` to `cntxt`. A Machine-Mode `WSR CNTXT` can enter User Mode, which is
    why that hypothesis exists.

**Theorems that are now false and must be replaced, not patched:**

| Old theorem (file) | Why it is false | Replacement |
|--------------------|-----------------|-------------|
| `wsr_cannot_reach_int_slots`, `decodeAndExecute_int_frame`, `execute_int_frame`, `step_preserves_int_slots` (Privilege) | The slots are now software-writable CSRs | A frame lemma over `decodeAndExecute`: only `WSR RSCIR`/`WSR CNTXT`, interrupt entry, and `RETI` change `RSCIR` or the interrupt fields of `CNTXT` |
| `wsr_privs_does_not_survive_return` | Writing `RingIr` now chooses the restored ring | `wsr_ringIr_chooses_return_ring` (CX-15), with hypotheses: Machine Mode, I and P enabled, effective interrupt context, the written value keeps `InIr = 1` and `Ring = 0` (otherwise `RETI` faults or runs in User Mode), and a pc bound. Conclusion: `RETI` sets `Ring` to the written `RingIr`. |
| `step_clears_int_pending` | `PendIr` latches | `step_preserves_pendIr_when_masked`, `interrupt_clears_pendIr`, `interrupt_vector_fault_clears_pendIr`, `assertPin_noop_when_halted_or_disabled` |
| `interrupt_transparent` | Entry now changes visible CSRs | Restate for `RSCRATCH0/1`, `FLAGS`, `pc`, `Ring`, `EnIr`, and the `CNTXT` fields other than `PendIr` and the saved ones. Claim `InIr` is preserved only under `q.cntxt.inIr = false`, since `State.interrupt` does not itself require `canInterrupt`. Also state what changes: `RETIR`, `RSCIR`, `FlagsIr`, `RingIr`, `PendIr = 0`. |
| `extns_write_preserves_contexts` (Extensions) | Effective contexts depend on `EXTNS` | `extns_write_preserves_cntxt`: the raw word is unchanged |
| `privs_*`, `*_privs_*`, `privsUpdate_*`, `privs_readable_not_writable` | `PRIVS` is gone | The `Ring`-based equivalents, plus `cntxt_readable_not_writable` |
| `syscall_saves_privs`, `interrupt_saves_privs`, `interrupt_privs_round_trip` | The save is conditional on P (S6) | Conditional versions, plus `interrupt_entry_with_p_disabled_preserves_ringIr` |
| `no_nested_interrupt`, `retsc_improper_context`, `retir_improper_context`, `interrupt_preempts_instruction`, `faultAt_frame`, `interrupt_vector_unreadable_frame` | They need restating | Restate for effective contexts, raw status bits, the `PendIr` condition, and the `PendIr` fault-frame exception |

**New theorems.** These come from section 11, where the behavior is provable at the model level.
Put the CX ID in each theorem's doc comment, so `grep CX-NN` finds both the proof and the test.

- `cntxt_merge_respects_extensions` (5.1, CX-03)
- `pendIr_ignores_wsr` (CX-03)
- `enIr_clear_masks` (CX-06, CX-08)
- `unmask_takes_pending_next` (CX-07; mostly definitional, but it pins E9)
- `tail_chain_after_reti` (CX-09)
- `interrupt_vector_fault_no_livelock` (CX-11)
- `reset_masks_interrupts` (CX-01)
- `syscall_ignores_inIr_when_interrupt_disabled` (CX-17)
- `assertPin_noop_when_halted` (CX-12)

### 9.7 D.7: Docs

- In the `hardware.qmd` "Interrupt Injection" section, state the 4.2 visibility rule. Also say that
  `PendIr` latches across steps while masked, and that an assertion on a halted state or with I
  disabled has no effect.

### 9.8 Verification

- `lake build` is green, with no `sorry`.
- `q0` smoke runs over the bringup binaries with all extensions (`0xF`):
  - `inttest` with no schedule reports `INTTEST_NO_INTERRUPT`.
  - `inttest` with `-i <k>` reports `INTTEST_SUCCESS` for every k before its loop ends.
  - For a k before `EnIr` is set, the trace shows `PendIr = 1` from state k until the interrupt is
    taken right after the `WSR`.
  - `mputest` and `synctest` succeed.
- A trace with an edge inside the handler shows the tail-chain: at the next entry, `RETIR` equals
  the `RETI` target.
- `qi <state> 0 0` prints the state with `PendIr = 1`, provided I is enabled and the state is not
  halted.

---

## 10. Stage E: `misa-hw` and Its Test Suite

**Running the tests:**
- Run `cd misa-hw && ./venv/bin/python -m pytest -q` (about 3.5 minutes) with `MISA_SPEC_EXE`
  pointing at the stage D binary.
- Add `--exhaustive`, `--latency=random|fixed1|fixed4`, and `--compare=final` for the wider runs.
- When validating tests by mutating design modules, clear `misa_hw/__pycache__` or set
  `PYTHONDONTWRITEBYTECODE=1`. Stale bytecode has caused phantom passes before.

### 10.1 `misa_hw/grammar.py`

- In `CsrReg`, replace `PRIVS` with `RSCIR = 0b1010`, and add `CNTXT = 0b1111`.
- Add a `CNTXT` field enum: an `IntEnum` of the masks `RING = 0x0001`, `EN_IR = 0x0002`,
  `PEND_IR = 0x0004`, `FLAGS_IR = 0x0F00`, `RING_IR = 0x1000`, `IN_IR = 0x2000`,
  `RING_SC = 0x4000`, `IN_SC = 0x8000`. Add the implemented mask. Hoist these constants rather than
  repeating literals.

### 10.2 `misa_hw/init.py`

- `CsrRegInit`: remove `privs`; add `rscir` and `cntxt`.
- `CoreInit`: remove `in_syscall`, `in_interrupt`, `int_pending`, `int_rscratch`, `int_flags`,
  `syscall_privs`, and `int_privs`.
- Bit 2 of `CsrRegInit.cntxt` initializes the core's `pend_ir` flop, and its snapshot (4.5). It
  does not initialize anything in `CsrRegFile`.

### 10.3 `misa_hw/csr_reg_file.py`

- **Storage:** `rscir` (16 bits), and `cntxt` holding the implemented bits except bit 2.
- **New input `pend_ir: In(1)`:**
  - The core drives it with the boundary snapshot (4.5).
  - It is inserted as bit 2 of `read_data` when `read_csr_reg == CNTXT`, and as bit 2 of
    `cntxt_data: Out(16)`.
- Remove `privs_data`.
- **Writes:**
  - `CNTXT` is written with `merge(cntxt, write_data, extns)`, using the file's own `extns`. Every
    core-driven `CNTXT` write uses this port (5.1).
  - `RSCIR` is written plainly.

### 10.4 `misa_hw/decoder_unit.py`

- Availability: `RSCIR` needs I; `CNTXT` needs any of S/I/P.
- `csr_user_readable`: `SADDR`, `RADDR`, `FLAGS`, `CNTXT`. `csr_user_writable` is unchanged.

### 10.5 `misa_hw/misa_core.py`

**Datapath:**
- Delete the shadow signals (`in_syscall`, `in_interrupt`, `int_rscratch`, `int_flags`,
  `syscall_privs`, `int_privs`).
- `user_mode = P & cntxt.Ring`.
- Effective context nets for `decode`'s fault conditions: `in_sc = S & cntxt.InSc` and
  `in_ir = I & cntxt.InIr`. The raw bits go into the `CAUSE` status `Cat(...)`.

**Interrupt sampler (`elaborate_interrupt_sampling`):**
- `pend_ir` follows 5.2: set on `int_edge & I & (state != HALTED)`, clear at the two take points,
  and set wins.
- `pend_ir_seen` is updated from `pend_ir` on `boundary_passed`, and drives
  `csr_reg_file.pend_ir`.
- Remove the old "clear at every `boundary_passed`" discard.
- `can_interrupt = I & EnIr & ~InIr`, and `take_interrupt = pend_ir & can_interrupt`, using the
  **live** flop.

**Trap sequence.** No new FSM state is needed.

| State | Fault | System call | Interrupt | Reset |
|-------|-------|-------------|-----------|-------|
| `FETCH_LO` (take) | - | - | clear `pend_ir`; `vector_sel = INTERRUPT` | - |
| `VECTOR_LO` | write `CNTXT` with `Ring = 0` (the merge makes this a no-op without P) | - | - | - |
| `VECTOR_HI`, on `mem_ready` | - | - | write `RSCIR = RSCRATCH0:RSCRATCH1`, using both general-purpose read ports | - |
| `TRAP_LINK` | `FAULT` | `RETSC` | `RETIR = pc` | nothing |
| `TRAP_ENTER` | `pc` | `CNTXT`: `RingSc = Ring`, `Ring = 0`, `InSc = 1`; `pc` | `CNTXT`: `RingIr = Ring`, `Ring = 0`, `FlagsIr = FLAGS`, `InIr = 1`; `pc` | `pc` only (writes no CSR) |

- **Why `RSCIR` is written in `VECTOR_HI`.** The write is gated on `mem_ready`, the same pattern
  `EXECUTE_LD_STK` uses. It happens only once the vector read has succeeded, and nothing after
  `VECTOR_HI` can fault. On a failed vector read, `pend_ir` has already been cleared, and nothing
  else of the entry is committed (E2, E3).
- **`TRAP_ENTER` and `PRIVS` today.** `TRAP_ENTER` currently writes `PRIVS = 0` for every
  `vector_sel`, including RESET. Under the new table, reset and fault entries write no `CNTXT` in
  `TRAP_ENTER`. The fault's ring clear lives only in `VECTOR_LO`.

**Returns.** Each uses one CSR read and at most one CSR write per state:

- `EXECUTE_JMP_CSR`, `RETSC` case: read `RETSC` into `pc`, and write `CNTXT` (`Ring = RingSc`,
  `InSc = 0`).
- `EXECUTE_JMP_CSR`, `RETIR` case: read `RETIR`, which is already selected by
  `read_csr_reg = decoder.csr`, and latch it into `pc`. Then go to `EXECUTE_RETIR_HI`.
- `EXECUTE_RETIR_HI`: read `RSCIR`, write `RSCRATCH0` from the high byte, and write `FLAGS` from
  `cntxt_data[8:12]`.
- `EXECUTE_RETIR_LO`: read `RSCIR`, write `RSCRATCH1` from the low byte, and write `CNTXT`
  (`Ring = RingIr`, `InIr = 0`).
- No `data_buf` staging is needed.

**Outputs:**
- Remove `in_syscall_data`, `in_interrupt_data`, `int_pending_data`, and `user_mode_data`.
- `MisaCore.cntxt_data` (already documented in `hardware.qmd`) is `CsrRegFile.cntxt_data` with
  bit 2 replaced by the **live** `pend_ir`, for the diagnostic views and the harness.
- `CoreState` and `CORE_STATE_CODES` are unchanged.

**Every new `CNTXT` value** is built combinationally from `cntxt_data`, the pre-write value (E13),
and written once.

### 10.6 `misa_hw/tt_um_misa.py`

- `CORE_STATUS` bits: `MisaCore.cntxt_data[15]` (InSc), `[13]` (InIr), `[2]` (live PendIr).
- `MEMORY_STATUS` ring bit: `MisaCore.cntxt_data[0]` (raw).

### 10.7 Tests: Infrastructure

- **`tests/state.py`:**
  - Update `CSR_REG_NAMES` and `CSR_WRITE_MASKS`: `cntxt` uses the implemented mask `0xFF07`, and
    `rscir` uses `0xFFFF`.
  - In the CSR-to-extension map, set `CNTXT` to `Extn.SYSCALL | Extn.INTERRUPT | Extn.PRIVILEGE`.
    `csr_available` already treats the value as an any-of bitmask.
  - Remove `0b1111` from `RESERVED_CSRS`. It is used by `test_units.py` and `test_directed.py`.
  - Update `USER_READABLE_CSRS`.
  - Delete the seven scalar fields from `MisaState` and its serialization. No compatibility
    handling.
  - Remove `BOUNDARY_IGNORED`, which is empty under 4.2, and its imports in `compare.py` and
    `test_interrupts.py`.
- **`tests/target.py`:**
  - Sample `cntxt` from `MisaCore.cntxt_data` (live `PendIr`) and sample `rscir`.
  - Remove the shadow-signal sampling.
  - Re-check the E17 margins.
- **`tests/test_harness.py`:** `_halted_state` builds the removed fields; update it.
- **`tests/generators.py`:**
  - Add a helper that produces `WSR CNTXT` words for a field set. Use it everywhere instead of
    literal values.
  - `USER_MODE_WORDS` currently writes `0x0001`, which clears `EnIr`. Any user-mode program that
    must still take interrupts writes `RING | EN_IR` (`0x0003`).
  - Seeds `S7`/`S8` can now be set up with `WSR CNTXT`. Keep `S8` entering through a real
    pin-driven interrupt, with `EnIr` set first, so that `RETIR` is meaningful, as the current seed
    check requires.
  - Generators must set `EnIr` whenever a schedule expects an interrupt to be taken (E15).
  - Generators must never produce `CNTXT` bits for disabled, non-toggleable extensions (E5).
  - Generators must never schedule edges in halting transitions (4.3) or in transitions that
    toggle I (E18).
  - Edges may land in transitions that read `CNTXT`, because of the boundary snapshot (4.5).

### 10.8 Tests: Campaigns

**`test_units.py`:**
- Exhaustive `CsrRegFile` `CNTXT` merge over all 16 `EXTNS` values and a set of write patterns,
  against a reference `merge` written from 2.3. Cover `PendIr` from the input, reserved bits, and
  both two-extension fields.
- `DecoderUnit` availability and user-readable tables.
- Update the existing write-mask readback check, which writes `0xFFFF` and expects the write mask
  back. With all extensions enabled and the `pend_ir` input at 0, `cntxt` reads back `0xFF03`.
  Also update the `PRIVS` decode vector and the `privs_data` tap.

**`test_sweep.py` / `test_pairs.py`:**
- Seeds as described in 10.7.
- The every-word sweep (`FULL_GRID`) only runs with `EXTNS` set to `0xF` and `0x0`. Coverage under
  all 16 values comes from `test_representative_encodings_match_under_every_extension_set`, using
  seed S1. S1's register values (`0x01`-`0x0F`) never set `CNTXT` bits 12-15.
- Add a seed, or a parameter to that test, whose register pairs carry high-byte patterns (for
  example `0xF0`/`0xFF`), so the differential test exercises `RingIr`/`InIr`/`RingSc`/`InSc`
  under the merge. CX-03 is the main check; this is the cross-check against the oracle.

**`test_interrupts.py` strategy (the largest piece of stage E test work):**
- Tests whose subject is **pin timing** observe `PendIr` at boundaries directly, with `EnIr = 0`
  and no prologue, because `PendIr` is now architectural. A landing is the first boundary where
  `PendIr = 1`. This covers:
  - `test_the_first_cycle_of_a_run_cannot_produce_a_pin_edge`
  - `test_the_window_in_which_a_pin_assertion_lands_on_a_boundary`
  - `test_every_pin_assertion_in_a_window_lands_on_its_boundary`
  - `test_a_pin_schedule_which_cannot_fire_is_refused`
- Tests whose subject is **taking** interrupts enable them first.
  - Either use one shared `ENABLE_INTERRUPTS` prologue (words plus a named step count) that
    `PinProgram` prepends and adds to `steps`, or inject `EnIr` through `CoreInit`/state.
  - Pick one mechanism and use it everywhere. The prologue shifts every hard-coded step index, so
    express those indices relative to the named count.
- **Negative tests** assert on `PendIr`, not only "no handler entry". Otherwise they pass whatever
  the hardware does.

Cases that change:

| Test | New expectation |
|------|-----------------|
| `test_a_pin_edge_during_an_interrupt_entry_is_discarded` | latched; taken after `RETI` (tail-chain) |
| `test_a_pin_edge_during_a_return_from_an_interrupt_is_lost` | latched; taken right after `RETI` |
| `test_int_07_a_pin_edge_inside_an_interrupt_context_is_discarded` | latched; taken after `RETI` |
| `test_int_09_a_pin_edge_after_a_halt_does_nothing` | Its central assertion flips. For pulses that land after `HALTED`, assert `PendIr == 0`. The `after = 0` case becomes the design-only documented case from 4.3. It needs no `EnIr`. |
| `test_int_08_an_edge_lost_while_disabled_is_not_revived_by_enabling_the_extension` | This runs with `EXTNS = D` only, where `CNTXT` does not decode. The `EnIr` write must come *after* the `WSR EXTNS` that enables I. |
| `test_an_injected_pending_interrupt_is_taken_at_the_first_boundary` | Inject through `cntxt` (`PendIr` plus `EnIr`). |
| `test_an_interrupt_taken_in_user_mode_returns_to_user_mode` | The User Mode setup writes `RING | EN_IR`. |
| `test_rst_04_*` | Still hold. The "discarded" case asserts `PendIr == 0`. The "taken when next asserted" case sets `EnIr` first. Add a sibling: an edge before `EnIr` is set is taken right after the `WSR`. |
| `test_inttest_reports_what_the_pin_gave_it` | `INTTEST_EARLY` and `INTTEST_ERASED` both become `INTTEST_SUCCESS` (E15). |
| `test_inttest_runs_in_lockstep_with_the_pin_driven` | For edges before the `EnIr` write, `landing` is the boundary after that write, not `step`. |

INT-08's other case, INT-10, INT-11, INT-01, VEC-05, and the PC-overflow and held-pin cases keep
their meaning, but must enable interrupts. VEC-05 additionally checks that `PendIr` is cleared and
that the handler is not re-interrupted (no livelock).

**`test_directed.py`:**
- Update the context and privilege cases (about 99 references to removed fields) to `CNTXT`.
- Add the non-pin section 11 cases: the `WSR CNTXT` merge, User Mode access, raw `CAUSE` status,
  `InIr` ignored with I disabled, software-driven `InSc`/`InIr`, and so on.

**Catalogue guard (`test_the_catalogue_is_implemented_or_deferred`):**
- Add `"CX": <count>` to `CATALOGUE` in `test_directed.py`.
- Name each case's test `test_cx_NN_...`, in `test_directed.py` or `test_interrupts.py`
  (`CATALOGUE_MODULES`).
- Existing tests keep their existing IDs, and CX numbering stays contiguous. Where an existing test
  already covers a CX behavior, the CX test may be a thin wrapper around shared helpers.

**`test_programs.py`:** `inttest` expects `INTTEST_NO_INTERRUPT` without the pin and
`INTTEST_SUCCESS` with it. `mputest` uses `CNTXT`.

**`test_weighted.py`:** add an `interrupts` profile with:
- random `EnIr` toggling (the read-modify-write sequence)
- handler bodies that rewrite `RSCIR`/`RETIR`
- nesting by clearing `InIr`

Under 4.5's snapshot, its random `RSR CNTXT` reads are safe.

### 10.9 Docs (Deferred From Stage A)

- **`docs/arch/hardware.qmd`, trap sequence:**
  - Change "a failed vector read does not have any side effects" to "...other than discarding the
    pending interrupt".
  - State that `PendIr` is cleared when the interrupt is taken at `FETCH_LO`.
  - State that `RSCIR` is written on the final cycle of a successful interrupt vector read.
  - Fix the `TRAP_ENTER` row: the fault's ring clear is in `VECTOR_LO`, and reset writes no CSR.
- **`hardware.qmd`, `RETI` states:** describe the `RETIR` read in `EXECUTE_JMP_CSR`, and the `HI`/
  `LO` split.
- **`hardware.qmd`, `CsrRegFile` ports:** add `pend_ir`, and describe the `CNTXT` merge and the
  `RSCIR` storage.
- **`hardware.qmd`, `MisaCore`:** describe the `PendIr` set/clear rule, the `HALTED` gate, the
  boundary snapshot used by `CNTXT` reads (4.5), and that `MisaCore.cntxt_data` carries the live
  bit.
- **`misa-hw/tests/README.md`:** update seeds `S7`/`S8`, `inttest`, the interrupt campaign
  description, and the CX catalogue. Remove `BOUNDARY_IGNORED` from it.
- Regenerate the tracked PDF with `make docs` after the `hardware.qmd` edits.

### 10.10 Verification

- The quick suite, the exhaustive units and sweep, the latency variants, and `--compare=final` are
  all green.
- Every section 11 case has a `test_cx_NN_` test, enforced by the catalogue guard.

---

## 11. Behavior Catalogue (Stage D Theorems and Stage E Tests)

IDs are `CX-NN` and contiguous. Stage E names tests `test_cx_NN_...`, and stage D puts the ID in
the doc comment of the corresponding theorem.

| ID | Behavior | Manual |
|----|----------|--------|
| CX-01 | Reset: `CNTXT = 0`, `RSCIR = 0`, interrupts disabled | reset |
| CX-02 | An edge after reset with `EnIr = 0` sets `PendIr` and is not taken. The `WSR` that sets `EnIr` is followed immediately by entry. | reset, masking |
| CX-03 | `WSR CNTXT` merge: disabled-extension fields unchanged, `PendIr` unchanged, reserved bits 0, and two-extension fields need both extensions (all 16 `EXTNS` values) | csrreg `CNTXT` |
| CX-04 | User Mode: `RSR CNTXT` and `JMP CNTXT` are allowed; `WSR CNTXT` raises "Privileged instruction"; `RSCIR` is privileged for all three | Privilege Ext |
| CX-05 | `CNTXT` decodes iff any of S/I/P is enabled; `RSCIR` decodes iff I is enabled | csrreg |
| CX-06 | Masked by `EnIr = 0`: latches. Masked by `InIr = 1`: latches. I disabled: discards. | masking |
| CX-07 | Unmasking by `WSR` (`EnIr` set, `InIr` cleared), by `RETI`, and by `WSR EXTNS` enabling I takes the pending interrupt at the very next boundary | masking |
| CX-08 | A `WSR` that clears `EnIr` blocks the very next boundary, even with `PendIr` set | csrreg `CNTXT` |
| CX-09 | Tail-chain: an edge in the handler is taken right after `RETI`, with `RETIR` equal to the `RETI` target | masking |
| CX-10 | An edge during interrupt entry sets `PendIr` again | triggering |
| CX-11 | An unreadable interrupt vector clears `PendIr`, commits no entry, and does not livelock | triggering, faults, memory |
| CX-12 | Halted: an edge does not set `PendIr` | triggering |
| CX-13 | `RETI` restores `RSCRATCH0/1` from `RSCIR`, including software-modified values (byte order) | `RETI`, `RSCIR` |
| CX-14 | `RETI` restores `FLAGS` from `FlagsIr`, including software-modified values | `RETI` |
| CX-15 | `Ring` is saved and restored only with P enabled, and a `WSR` of `RingIr`/`RingSc` chooses the return ring | Privilege Ext |
| CX-16 | P enabled inside a handler entered with P disabled: `RETI` restores the stale `RingIr` | Privilege Ext |
| CX-17 | `InIr = 1` with I disabled: `SYSCALL` and `RETS` do not fault; with I re-enabled, they do | csrreg `CNTXT`, extensions |
| CX-18 | Context-fault `CAUSE` status carries the **raw** `InSc`/`InIr` | csrreg `CAUSE` |
| CX-19 | Software sets `InIr` without an interrupt: `RETI` is legal, and uses whatever `RETIR`/`RSCIR`/`FlagsIr` hold | masking, csrreg |
| CX-20 | Context switch: the handler rewrites `RSCIR`, `RETIR`, and the `CNTXT` high byte, and `RETI` resumes the other thread exactly | csrreg, calling conventions |
| CX-21 | Nesting: save `CNTXT`/`RETIR`/`RSCIR`, clear `InIr`, take a nested interrupt, set `InIr`, restore, then `RETI` | csrreg |
| CX-22 | An interrupt preempts the `PC = 0xFFFF` fetch, and the fault follows after the return. A sequential-overflow fault precedes the interrupt. | triggering |
| CX-23 | Interrupt entry leaves `CAUSE`/`FAULT` unchanged | triggering |
| CX-24 | A fault inside an interrupt context keeps `InIr` (masked through the fault handler), and leaves `EnIr` and `PendIr` unchanged. A `PendIr = 1` held across the fault is taken after `RETI`. | faults |
| CX-25 | The read-modify-write disable sequence is safe with an interrupt landing between its instructions | csrreg `CNTXT` |
| CX-26 | An interrupt is allowed inside a system call context; `RETS` inside an interrupt context faults | extensions |
| CX-27 | `WSR EXTNS` does not change `CNTXT`; re-enabling I with a retained `PendIr` takes it | Dynamic HW |
| CX-28 | Software-driven `InSc`: set `InSc`, and `SYSCALL` raises "Improper system call"; clear `InSc`, and `RETS` raises "Improper return context" | extensions |
| CX-29 | Double fault on the interrupt path: interrupt vector unreadable and fault vector unreadable means halt, with `PendIr = 0` and `FAULT = 0xFFFC` | memory, faults |
| CX-30 | `WSR CNTXT` at `0xFFFE`, setting `EnIr` while `PendIr = 1`: the write is kept, the sequential-overflow fault clears `Ring` from the *new* value, and the interrupt preempts the fault handler's first instruction | faults, triggering, csrreg |
| CX-31 | P disabled inside a handler entered with P enabled: `RETI` does not restore `Ring` | Privilege Ext |
| CX-32 | `RSR CNTXT`/`JMP <cmp> CNTXT` with an edge landing during it reads `PendIr` as of its own boundary (4.5) | csrreg `CNTXT` |

---

## 12. Stage A Leftovers (Optional, Owner's Call)

- `_isa_base_instructions.qmd`: the "Meaning" formalism list does not define the
  `Special[CSR.Field]` notation, which the new pseudo-code relies on heavily.
- `_isa_reset.qmd`: say explicitly that the reset-vector read happens after the processor is taken
  out of reset, so edges during it are latched. `misa-hw`'s `pin_for_step(0)` relies on this.
- `_isa_csrreg.qmd`, `CAUSE` Control Event table: say that the `CNTXT.InSc`/`InIr` status bits are
  the raw field values, regardless of whether the owning extension is enabled (S11). Today that
  decision is recorded only in this plan.
- `hardware.qmd`: deferred to stages D and E (9.7, 10.9).

---

## 13. Working Conventions

- Each stage leaves its own component building and its own checks green, except for the documented
  cross-stage breakage (7.5). The owner reviews and commits per stage.
- `deprecated/` is out of scope.
- Python:
  - annotate everything
  - hoist constants (`ClassVar` or enums)
  - consolidate colliding tests rather than packaging them
  - no `__init__.py`
- Lean: ASCII notation, no Mathlib, and the import constraints in section 9.
- If the manual does not answer an implementation question, stop and raise it. Do not encode a
  guess in one implementation, because the differential testbench would then enshrine it.
