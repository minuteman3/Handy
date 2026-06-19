# Handy — Code Review & Findings

**Subject:** `Handy`, a virtual **ARM7TDMI (ARMv4T) CPU emulator** in ~2,000 lines of Haskell (10 modules under `src/Handy/`), originally a Trinity College Dublin undergraduate final-year project.
**Review date:** 2026-06-19
**Method:** A 23-agent review team (one reviewer per module plus one per architectural concern) with adversarial verification of every medium-or-higher finding, cross-checked against a manual line-by-line read of all 10 modules.

Each finding has a stable ID (e.g. `C1`, `H3`). The accompanying test suite (`test/Spec.hs`) references these IDs, so every documented bug has an executable counterpart.

---

## Verdict

The **architecture is genuinely good**: clean module separation, a pure ALU, a typed instruction GADT, and a symmetric binary encoder/decoder. The **implementation has a high density of real ARM-correctness bugs**, several of which silently produce wrong results and several of which are guaranteed runtime crashes on perfectly legal instructions. The root cause is the complete absence of automated tests — every bug below is the kind a one-line assertion would have caught.

Headlines: **`SBC`/`RSC` add instead of subtract** (C1); **immediate `LSR`/`ASR` shift the wrong direction** (C2); the **carry flag is wrong for any operand with bit 31 set** (C3); **executing `ADC`/`SBC`/`RSC`/`BIC` crashes the emulator** (C4); and **block transfers only ever move three registers** (C5).

### Review numbers

| Metric | Count |
|---|---|
| Reviewer agents | 23 |
| Raw findings → confirmed (after adversarial verification) | 133 → 82 |
| Distinct confirmed defects (this document, duplicates merged) | 47 |
| False positives filtered out (see *Calibration*) | 5 |
| Unimplemented-feature / scope gaps | 14 |

### Severity dashboard

| Severity | Distinct findings |
|---|---|
| 🔴 Critical | 5 |
| 🟠 High | 16 |
| 🟡 Medium | 17 |
| ⚪ Low | 9 |
| 📦 Scope (unimplemented ARM features) | 14 |

---

## 🔴 Critical — wrong results & crashes on everyday instructions

### C1 — `SBC` and `RSC` *add* instead of subtract
- **Location:** `src/Handy/ALU.hs:141` (`computeSbc`), used at `:78` (SBC) and `:88` (RSC) · **Category:** correctness
- **What:** `computeSbc sr x y = x + y + if not (carry sr) then 1 else 0`. ARM defines `SBC = Rn − op2 − NOT(C)` and `RSC = op2 − Rn − NOT(C)`. This computes `x + y + …`. It reads like a copy of the correct `computeAdc` with the carry condition flipped but the `+`→`−` never made. Compounding it, the flag setter is `setSRarith3`, which derives carry/overflow from *subtraction* — so the value is an add while the flags describe a subtract.
- **Fix:** `computeSbc sr x y = x - y - if carry sr then 0 else 1`. The existing operand swap at `:88` then makes `RSC` correct for free.

### C2 — Immediate-specified `LSR`/`ASR` perform a **left** shift
- **Location:** `src/Handy/ALU.hs:342-348` (`computeShiftR`, `ArgC` branch, line `:345`) · **Category:** correctness
- **What:** `result = val \`shiftL\` degree` inside a function named `computeShiftR`. `computeShift` routes both `ASR` and `LSR` with an immediate amount through here, so `MOV R0, R1, LSR #4` and `…, ASR #4` shift the wrong way. The register-amount branch (`:352`) correctly uses `shiftR`, so only the immediate form — the common one — is broken.
- **Fix:** change `shiftL` to `shiftR`. The ASR/LSR distinction is already handled upstream by Int32-vs-Word32 type threading (`computeShift`, `:313`/`:315-317`).

### C3 — Carry flag is wrong whenever an operand has bit 31 set
- **Location:** `src/Handy/Util.hs:13-17` (`isCarry`) · **Category:** correctness
- **What:** `a' = fromIntegral a :: Word64` **sign-extends** an `Int32`, so a negative/large operand fills bits 32–63 and the bit-32 carry test is meaningless. `isCarry (+) (-1) 1` returns `False`; real ARM (`0xFFFFFFFF + 1`) sets carry. This is the sole carry source for *every* arithmetic data-processing instruction (`ADD/ADC/SUB/SBC/RSB/RSC/CMP/CMN`), so C is unreliable for any value with the top bit set.
- **Fix:** mask through `Word32` first: `a' = fromIntegral (fromIntegral a :: Word32) :: Word64`.

### C4 — Executing `ADC`/`SBC`/`RSC`/`BIC` crashes
- **Location:** `src/Handy/Instructions.hs:130-147` (`getS`) · **Category:** correctness
- **What:** `getS` has no clause for `ADC`, `SBC`, `RSC`, `BIC`, `UMULL`, `UMLAL`. Every data-processing instruction passes through `ALU.compute`, whose first line calls `getS i`, so executing any of these is a **non-exhaustive-pattern runtime crash**. It compiles silently only because no `-Wincomplete-patterns` flag was set.
- **Fix:** add the missing clauses (`ADC/SBC/RSC/BIC` carry their `S` field; `UMULL/UMLAL` carry it too). Enable `-Wincomplete-patterns`.

### C5 — `LDM`/`STM` only ever move three registers
- **Location:** `src/Handy/CPU.hs:166` (STM) and `:179` (LDM) · **Category:** correctness
- **What:** `range = [start, start+4, end]` is a **three-element list literal**, not the arithmetic sequence `[start, start+4 .. end]`. The transfer address list is hardcoded to three entries regardless of register count. It works for exactly 3 registers (the only case the demos exercise) and is wrong otherwise.
- **Fix:** `range = [start, start+4 .. end]`.

---

## 🟠 High — flags, shifts, branches, and round-trip breaks

### H1 — `ADC`/`SBC`/`RSC` C/V flags ignore the carry-in
- **Location:** `src/Handy/ALU.hs:67-90`, `:236-248` · **Category:** correctness
- **What:** the *value* folds in C correctly via `computeAdc`/`computeSbc`, but `setSRarith2`/`setSRarith3` recompute C and V from `a+b` alone (`isCarry`/`isOverflow` take no carry-in). At boundaries (`0xFFFFFFFF + 0 + 1`) the emitted carry/overflow is wrong — breaking exactly the multi-word arithmetic these instructions exist for.
- **Fix:** derive C/V from the actual three-input result (pass the carry-in into a dedicated setter, or compute from the 64-bit sum that includes it).

### H2 — Taken branches skip the instruction at the target
- **Location:** `src/Handy/CPU.hs:45-48` (`run`), `:108-120` (B/BL) · **Category:** correctness
- **What:** on a taken `B`/`BL`, `execute` sets PC and the wrapper flushes the pipeline, but `incPC` then **still runs**, leaving PC at `target+4`. The instruction at `target` is never fetched. `BX` deliberately compensates with a `-4` (`:128`) — the author knew about the interaction but applied the fix only to `BX`. The hand-written demo offsets are off-by-one in a way that exactly cancels this, so the demos appear to work while neither side is individually ARM-correct.
- **Fix:** do not `incPC` on the cycle a branch (or any PC write) is taken — or set the branch target to `T-4` so the unconditional `incPC` lands on `T` (the approach `BX` already uses).

### H3 — `TST`/`TEQ` discard the barrel-shifter carry-out
- **Location:** `src/Handy/ALU.hs:102-110` · **Category:** correctness
- **What:** both compute the shifter carry then pass the *original* status register into `computeArith`, so `TST`/`TEQ` with a shifted operand never update C. The other six logical ops thread `sr'` correctly — only these two regressed.
- **Fix:** pass the shifter-updated `sr'` (as `AND`/`ORR`/etc. do).

### H4 — `ASR #0` (= `ASR #32`) returns 0 instead of sign-extension
- **Location:** `src/Handy/ALU.hs:344-347` · **Category:** correctness
- **What:** the immediate `ASR`/`LSR` `degree == 0` branch returns `result = 0`. For `LSR #0`(=`#32`) the value 0 is right, but `ASR #0`(=`#32`) must return all-bits-of-bit-31 (`0` or `-1`). (Carry handling for the `#0` case is also conflated between the two.)
- **Fix:** handle `ASR #0` as `ASR #32` (sign-extend), distinct from `LSR #0`.

### H5 — `RRX` corrupts bit 30
- **Location:** `src/Handy/ALU.hs:365-370` · **Category:** correctness
- **What:** `result = c .|. (val \`shiftR\` 1)` on a *signed* `Int32` does an arithmetic shift, smearing the sign bit into bit 30 before the carry is OR'd into bit 31.
- **Fix:** perform RRX over `Word32` (logical shift), then place the old carry into bit 31.

### H6 — `ROR` by a register multiple of 32 → crash
- **Location:** `src/Handy/ALU.hs:376-385` (`computeRotateR`, `ArgR`) · **Category:** correctness
- **What:** the guard set covers `degree == 0` and `degree' > 0` but has no arm for `degree /= 0, degree' == 0` (i.e. a non-zero shift that is a multiple of 32) → non-exhaustive guard fall-through.
- **Fix:** add the `degree' == 0` (carry = bit 31, value unchanged) arm.

### H7 — `checkCondition` is missing `NV`
- **Location:** `src/Handy/ALU.hs:400-417` · **Category:** correctness
- **What:** no `NV` equation, so any instruction reaching `checkCondition` with `NV` crashes. `getCondition` can produce `NV`, and `NV` is otherwise repurposed by the decoder as `HALT`, but the gap is a latent crash.
- **Fix:** `checkCondition NV _ = False`.

### H8 — `SMLAL`/`UMLAL` accumulate corrupts the high word
- **Location:** `src/Handy/ALU.hs:221-226` (`computeLongArithAccum`) · **Category:** correctness
- **What:** the 64-bit accumulator is recombined without masking the low 32 bits, so a low word with bit 31 set sign-extends into the high word.
- **Fix:** mask each half to 32 bits before recombining (`fromIntegral (x :: Word32)`).

### H9 — `BX` discards the address mask
- **Location:** `src/Handy/CPU.hs:122-129` · **Category:** correctness
- **What:** it computes `Rm & 0xFFFFFFFE` into one register file and then overwrites that register with `Rm - 4` from the *original* value, so the alignment/Thumb-bit mask is thrown away.
- **Fix:** chain the two operations so the subtraction operates on the masked value.

### H10 — `UMULL`/`UMLAL` never decode; `decodeUMLAL` builds `SMLAL`
- **Location:** `src/Handy/Decoder.hs:77` (chain), `:109-131` (dead decoders, wrong constructor at `:130`) · **Category:** correctness
- **What:** `decodeMultiply` chains only `MUL <|> MLA <|> SMULL <|> SMLAL`. `decodeUMULL`/`decodeUMLAL` exist but are never tried, so unsigned long multiplies silently fail to decode — and `decodeUMLAL` even constructs an `SMLAL`. They *encode* fine, so the round-trip is broken.
- **Fix:** add both to the alternative chain; correct `decodeUMLAL` to build `UMLAL`.

### H11 — Register-shifted `AND`/`EOR`/`SUB`/`RSB` with `S=0` fail to decode
- **Location:** `src/Handy/Decoder.hs:310-321` (`decodeDataShiftReg`, `isDataProc`) · **Category:** correctness
- **What:** the `isDataProc` heuristic (bits 24/23/20) rejects register-shifted forms of the low opcodes when `S=0`, so they fall through to `JunkInstruction`.
- **Fix:** dispatch on the opcode field rather than the `isDataProc` bit heuristic.

### H12 — `decodeMisc` (BX) is over-broad
- **Location:** `src/Handy/Decoder.hs:199-204` · **Category:** correctness
- **What:** it keys only on bits 24/21/4, so some `TEQ`/`CMN` register-shift encodings get mis-decoded as `BX`.
- **Fix:** match the full BX pattern (bits 27-4 = `0001 0010 1111 1111 1111 0001`).

### H13 — Register-offset `LDR`/`STR` omit the I-bit (25)
- **Location:** `src/Handy/Encoder.hs:96-107` (`serialiseAddressingMode`, Reg forms) · **Category:** correctness
- **What:** register-offset addressing modes don't set bit 25, so they decode back as *immediate*-offset loads/stores.
- **Fix:** OR in `bit 25` for the `RegPreIndex`/`RegPostIndex` cases.

### H14 — `EA`/`FA`/`ED`/`FD` stack aliases encode without the L bit
- **Location:** `src/Handy/Encoder.hs:114-117` · **Category:** correctness
- **What:** the alias→`IA`/`IB`/`DA`/`DB` mapping is direction-only and ignores load-vs-store, so `LDMEA`/`STMEA` etc. emit the same P/U bits regardless of L.
- **Fix:** resolve stack aliases against the L bit (the `EA`/`ED`/`FA`/`FD` meaning differs for load vs store).

### H15 — `Show Instruction` is non-exhaustive (and poisons `Eq`)
- **Location:** `src/Handy/Instructions.hs:237-274` · **Category:** correctness
- **What:** no `show` clause for `UMULL`/`UMLAL` → crash. Because `Eq Instruction` is implemented *via* `show` (`:233`), the gap also breaks equality — which any round-trip test relies on.
- **Fix:** add the missing `show` clauses; replace the `show`-based `Eq` with a structural one.

### H16 — `isOverflow` subtraction path mishandles `INT_MIN`
- **Location:** `src/Handy/Util.hs:19-20`; subtraction call site `src/Handy/ALU.hs:245` · **Category:** correctness
- **What:** `isOverflow` is hardcoded for addition; the subtraction path calls `isOverflow a (negate b)`, and `negate (minBound :: Int32)` overflows back to `minBound`, giving the wrong V for `b = INT_MIN`.
- **Fix:** compute subtraction overflow directly (`signum a /= signum b && signum a /= signum result`) rather than via `negate`.

---

## 🟡 Medium — edge cases, partiality, design

| ID | Finding | Location |
|---|---|---|
| M1 | Register-specified shift amounts not masked to bits[7:0] | `ALU.hs:327-356` |
| M2 | `ASR` by register amount > 32 clears C instead of setting it to bit 31 | `ALU.hs:350-356` |
| M3 | `computeShiftL`/`computeShiftR` (`ArgR`) guards fall through for negative register shift amounts | `ALU.hs:327-333, 350-356` |
| M4 | `incPC` masks PC's low two bits → corrupts any instruction that writes PC | `CPU.hs:69-71` |
| M5 | Inconsistent PC compensation between `BX` (−4) and `B`/`BL` (none) — fragile pipeline-PC contract | `CPU.hs:108-129` |
| M6 | Space leak: fully-lazy `Machine` record + lazy `modify` accumulate thunks in the hot `run` loop | `CPU.hs:24-48` |
| M7 | `serialiseReg` doesn't normalise `SP`/`LR`/`PC`/`None` aliases → overflows the 4-bit register field | `Encoder.hs:125-126` |
| M8 | `serialiseCondition` not masked to 4 bits; `HS`/`LO` (enum 16/17) corrupt the low word | `Encoder.hs:48-49` |
| M9 | `Eq Instruction` implemented via `show` — fragile and structurally unsound | `Instructions.hs:233-235` |
| M10 | `show` for `LDM`/`STM` uses `init`/`last` → crash on an empty register list | `Instructions.hs:273-274` |
| M11 | `HS`/`LO` condition aliases serialise to the wrong opcode nibble via derived `Enum` values | `Instructions.hs:39-57` |
| M12 | `getCondition` is non-exhaustive on `UMULL`/`UMLAL` | `Instructions.hs:79-104` |
| M13 | `getCondition` returns `undefined` for `HALT`/`JunkInstruction` | `Instructions.hs:103-104` |
| M14 | Memory layout is big-endian, contrary to ARM7TDMI's conventional little-endian byte order | `Memory.hs:16-41` |
| M15 | No alignment handling / rotation for unaligned word/halfword access | `Memory.hs:16-24` |
| M16 | No banked registers — processor modes and exceptions cannot be modelled | `Registers.hs:53-70` |
| M17 | `deriving Enum` on `Register` is semantically broken due to the alias and `None` constructors | `Registers.hs:31-51` |

(Build/test mediums — *cabal pins to a 2013 toolchain*, *no test-suite stanza*, *missing round-trip property*, *no per-instruction unit tests* — are addressed directly by this branch; see *Remediation on this branch*.)

---

## ⚪ Low — hygiene, docs, scope-limited correctness

| ID | Finding | Location |
|---|---|---|
| L1 | `octetToWord` silently corrupts inputs whose byte length is not a multiple of 4 | `Main.hs:53-58` |
| L2 | `main` uses partial `head` on argv with no usage/error message | `Main.hs:62-64` |
| L3 | `computeStartEnd`/`updateReg` are non-exhaustive for `EA`/`FA`/`ED`/`FD` — **latent**: the decoder never emits these aliases (it normalises to `IA`/`IB`/`DA`/`DB`), so the crash is reachable only by constructing instructions directly in Haskell (as the GHCi `testProg6` does) | `CPU.hs:203-215` |
| L4 | CPSR omits the mode (`M[4:0]`), Thumb (`T`), and interrupt-disable (`I`/`F`) bits | `StatusRegister.hs:6-10` |
| L5 | `StatusRegister` `toConstant`/`fromConstant` are dead code (no `MRS`/`MSR` caller) | `StatusRegister.hs:19-31` |
| L6 | `chunkWord32` is dead code | `Util.hs:22-26` |
| L7 | `bitmask` relies on unguarded `Word32` wraparound at `i = 32` | `Util.hs:10-11` |
| L8 | `README` documents only `cabal repl`, not how to build/run the binary | `README.md:6-12` |
| L9 | `todo.md`/`problems.md` are stale (memory & S-flag are implemented; CPSR "done") | `todo.md`, `problems.md` |

---

## 📦 Scope gaps — unimplemented ARM features

These are honest boundaries rather than bugs, but the dissertation/instruction list implies broader coverage:

| ID | Missing feature | Location |
|---|---|---|
| S1 | `SWI`/`SVC` software interrupt — decoder returns `JunkInstruction` | `Decoder.hs:46-48` |
| S2 | `MRS`/`MSR` status-register transfers — stubbed to `empty` | `Decoder.hs:260-261` |
| S3 | `LDRH`/`STRH`/`LDRSB`/`LDRSH` halfword & signed loads | `Decoder.hs:54-59` |
| S4 | No undefined-instruction or exception trapping; an unknown word hard-`error`s the host | `CPU.hs:104` |
| S5 | `SWP`/`SWPB` atomic swap absent from the instruction set | `Instructions.hs:197-230` |
| S6 | Coprocessor ops (`CDP`/`LDC`/`STC`/`MCR`/`MRC`) entirely absent | `Decoder.hs:44-48` |
| S7 | `LDM`/`STM` don't enforce lowest-register ↔ lowest-address for decreasing modes | `CPU.hs:164-182` |
| S8 | `STM` stores the unadjusted PC value when `R15` is in the register list | `CPU.hs:166` |
| S9 | Loading `R15` via `LDM`/`LDR` doesn't model the pipeline-refill (return/interworking) semantics | `CPU.hs:131-186` |
| S10 | Instruction fetch is big-endian — consistent with the loader but not real little-endian ARM images | `CPU.hs:62-64` |
| S11 | `NV`-as-`HALT` conflates the architectural "Never" condition with end-of-program | `Decoder.hs:20-21` |
| S12 | No differential/golden testing against a reference ARM implementation | (whole project) |
| S13 | No `library` stanza — emulator logic is trapped in the executable, so nothing is importable for testing | `Handy.cabal` |
| S14 | Register-list serialisation uses `fromEnum` on aliases without masking; no decode inverse for empty-list / base-in-list edge cases | `Encoder.hs:150-156` |

---

## ✅ What's actually correct

To keep severity honest — a lot is right:

- **Condition-code logic is exact** (`ALU.hs:400-417`): all 16 conditions plus the `HS`/`LO` aliases match ARMv4T, and the `Condition` enum ordering matches the real 4-bit encoding.
- **The PC-reads-as-current+8 semantics are correct.** Because `run` calls `incPC` twice before the first instruction reaches the execute stage, an instruction at address `A` executes while `R15 = A+8`. (This was the one point reviewers disagreed on; tracing the pipeline cycle-by-cycle confirms it. It is *emergent* rather than explicit, hence fragile, but functionally correct for straight-line code.)
- **`MUL`/`MLA`/`SMULL` are correct end-to-end**, including the ARMv4 rule that `S` sets only N/Z.
- **The `BL` link value is correct**: `PC − 4 = (A+8) − 4 = A+4`, the address of the instruction after the `BL`.
- **`CMP`/`CMN`/`TST`/`TEQ` correctly never write a destination** (routed through the `None` pseudo-register whose `set` is a no-op) and correctly force `S`.
- The **memory/loader/fetch chain is big-endian but internally consistent**, so instructions and same-width data round-trip.
- **Encoder/decoder bit layouts for data-processing and multiply match** field-for-field.
- The **GADT instruction model**, the pure-ALU / `StateT` split, and the **symmetric encoder/decoder** are a clean, test-friendly design.

---

## 🔍 Calibration — false positives the verification pass removed

Adversarial verification rejected 5 plausible-but-wrong claims; recorded here so the confirmed list can be trusted:

1. **"PC+8 / pipeline semantics are not modelled"** (raised twice, plus a critic variant on `eval`) — **false**. The +8 offset is emergent from the double `incPC`; the claims read `eval`/`get PC` in isolation and missed the pipeline timing.
2. **"`compute'`'s `error` fall-through is reachable for `ADC`/`SBC`/`RSC`/`BIC`"** — **false**. Those have real clauses (`ALU.hs:67/77/87/117`); the fall-through is only for genuinely non-ALU instructions, which never reach `compute`.
3. **"Empty `other-modules` means non-`Main` modules won't compile/link"** — **false** as a build blocker. Cabal compiles imported modules transitively from `main-is`. The real build blocker is the 2013-era dependency pins (and the omission is still worth fixing for packaging hygiene — done on this branch via a `library` stanza).
4. **"`EA`/`FA`/`ED`/`FD` crash at runtime / `testProg6` crashes"** — **overstated**. The decoder normalises stack aliases to `IA`/`IB`/`DA`/`DB`, so a decoded program never hits the non-exhaustive `computeStartEnd`. The crash is reachable only via directly-constructed instructions → recorded as the narrower **L3**.
5. **"`BL` link is computed wrong (`PC−4`)"** — **false**. `PC−4 = A+4` is exactly the address following the `BL`.

---

## 🛠 Remediation on this branch

This branch (`review/audit-and-test-suite`) does **not** fix the emulator bugs (that is deliberately out of scope so the test suite can document them). It does:

1. **Modernise the build** (`Handy.cabal`): introduces a `library` stanza exposing the `Handy.*` modules (fixing **S13**), moves the executable to `app/Main.hs`, updates all dependency bounds to a current toolchain (fixing the 2013-pins build blocker), adds a `test-suite` stanza, and turns on `-Wall -Wincomplete-patterns` (without `-Werror`, so the partiality warnings are surfaced but non-fatal).
2. **Add a test suite** (`test/Spec.hs`, `tasty`): correct-behaviour assertions for the parts that work, and `expectFailBecause` tests for every critical/high defect above. Each known-bug test is **green while the bug exists** and turns **red the moment the bug is fixed**, forcing reclassification — a self-policing regression record. Test names carry the finding IDs (`C1`, `H3`, …) used in this document.
3. **Refresh stale docs** (`README.md`, `todo.md`, `problems.md`) to match reality (fixing **L8**, **L9**).

Running the suite:

```bash
cabal test                 # or: cabal run handy-tests
```

A green run means "all documented bugs are still present exactly as described, and all known-correct behaviour still holds." An unexpected pass on an `expectFail` test means a bug was fixed — re-classify it in this document and un-mark the test.
