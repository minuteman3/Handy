# Handy — Code Review & Findings

**Subject:** `Handy`, a virtual **ARM7TDMI (ARMv4T) CPU emulator** in ~2,000 lines of Haskell (10 modules under `src/Handy/`), originally a Trinity College Dublin undergraduate final-year project.
**Review date:** 2026-06-19
**Method:** A 23-agent review team (one reviewer per module plus one per architectural concern) with adversarial verification of every medium-or-higher finding, cross-checked against a manual line-by-line read of all 10 modules.

Each finding has a stable ID (e.g. `C1`, `H3`). The accompanying test suite (`test/Spec.hs`) references these IDs, so every documented bug has an executable counterpart.

---

## Verdict

The **architecture is genuinely good**: clean module separation, a pure ALU, a typed instruction GADT, and a symmetric binary encoder/decoder. The **implementation has a high density of real ARM-correctness bugs**, several of which silently produce wrong results and several of which are guaranteed runtime crashes on perfectly legal instructions. The root cause is the complete absence of automated tests — every bug below is the kind a one-line assertion would have caught.

Headlines: **`SBC`/`RSC` add instead of subtract** (C1); **immediate `LSR`/`ASR` shift the wrong direction** (C2); the **carry flag is wrong for any operand with bit 31 set** (C3); **executing `ADC`/`SBC`/`RSC`/`BIC` crashes the emulator** (C4); and **block transfers only ever move three registers** (C5).

> **Update (fixed on this branch):** every defect that has an executable test below has since been fixed. The first pass fixed all five criticals (C1–C5) and high-severity findings H3–H11, H13, H14, H16; a second pass then fixed the rest of the tested findings — **H1, H2, H12, H15, M1, M2, M3, M7, M8, M10, M11, M12, M13, M17, L3, S7, S8** (and M5 as a consequence of H2). Each fix's test was reclassified from an `expectFail` to a passing regression test. Individual findings are tagged **✅ Fixed** inline; see *Remediation on this branch* for the summary. What remains is genuinely untestable as a unit (space leaks, design/representation choices, and unimplemented-feature scope gaps) plus the M4/M15 characterisations of defensible behaviour.

### Review numbers

| Metric | Count |
|---|---|
| Reviewer agents | 23 |
| Raw findings → confirmed (after adversarial verification) | 133 → 82 |
| Distinct confirmed defects (this document, duplicates merged) | 50 |
| False positives filtered out (see *Calibration*) | 5 |
| Unimplemented-feature / scope gaps | 14 |

### Severity dashboard

| Severity | Distinct findings |
|---|---|
| 🔴 Critical | 5 |
| 🟠 High | 19 |
| 🟡 Medium | 17 |
| ⚪ Low | 9 |
| 📦 Scope (unimplemented ARM features) | 14 |

---

## 🔴 Critical — wrong results & crashes on everyday instructions

### C1 — `SBC` and `RSC` *add* instead of subtract
- **Location:** `src/Handy/ALU.hs:141` (`computeSbc`), used at `:78` (SBC) and `:88` (RSC) · **Category:** correctness
- **What:** `computeSbc sr x y = x + y + if not (carry sr) then 1 else 0`. ARM defines `SBC = Rn − op2 − NOT(C)` and `RSC = op2 − Rn − NOT(C)`. This computes `x + y + …`. It reads like a copy of the correct `computeAdc` with the carry condition flipped but the `+`→`−` never made. Compounding it, the flag setter is `setSRarith3`, which derives carry/overflow from *subtraction* — so the value is an add while the flags describe a subtract.
- **Fix:** `computeSbc sr x y = x - y - if carry sr then 0 else 1`. The existing operand swap at `:88` then makes `RSC` correct for free. · **✅ Fixed on this branch.**

### C2 — Immediate-specified `LSR`/`ASR` perform a **left** shift
- **Location:** `src/Handy/ALU.hs:342-348` (`computeShiftR`, `ArgC` branch, line `:345`) · **Category:** correctness
- **What:** `result = val \`shiftL\` degree` inside a function named `computeShiftR`. `computeShift` routes both `ASR` and `LSR` with an immediate amount through here, so `MOV R0, R1, LSR #4` and `…, ASR #4` shift the wrong way. The register-amount branch (`:352`) correctly uses `shiftR`, so only the immediate form — the common one — is broken.
- **Fix:** change `shiftL` to `shiftR`. The ASR/LSR distinction is already handled upstream by Int32-vs-Word32 type threading (`computeShift`, `:313`/`:315-317`). · **✅ Fixed on this branch.**

### C3 — Carry flag is wrong whenever an operand has bit 31 set
- **Location:** `src/Handy/Util.hs:13-17` (`isCarry`) · **Category:** correctness
- **What:** `a' = fromIntegral a :: Word64` **sign-extends** an `Int32`, so a negative/large operand fills bits 32–63 and the bit-32 carry test is meaningless. `isCarry (+) (-1) 1` returns `False`; real ARM (`0xFFFFFFFF + 1`) sets carry. This is the sole carry source for *every* arithmetic data-processing instruction (`ADD/ADC/SUB/SBC/RSB/RSC/CMP/CMN`), so C is unreliable for any value with the top bit set.
- **Fix:** mask through `Word32` first: `a' = fromIntegral (fromIntegral a :: Word32) :: Word64`. · **✅ Fixed on this branch.**

### C4 — Executing `ADC`/`SBC`/`RSC`/`BIC` crashes
- **Location:** `src/Handy/Instructions.hs:130-147` (`getS`) · **Category:** correctness
- **What:** `getS` has no clause for `ADC`, `SBC`, `RSC`, `BIC`, `UMULL`, `UMLAL`. Every data-processing instruction passes through `ALU.compute`, whose first line calls `getS i`, so executing any of these is a **non-exhaustive-pattern runtime crash**. It compiles silently only because no `-Wincomplete-patterns` flag was set.
- **Fix:** add the missing clauses (`ADC/SBC/RSC/BIC` carry their `S` field; `UMULL/UMLAL` carry it too). Enable `-Wincomplete-patterns`. · **✅ Fixed on this branch** (the six data-processing clauses added; `getS` is now **total** — a final `getS _ = error …` documents the non-ALU case, which is unreachable because only `compute` forces `getS` and the CPU calls `compute` solely on data-processing instructions).

### C5 — `LDM`/`STM` only ever move three registers
- **Location:** `src/Handy/CPU.hs:166` (STM) and `:179` (LDM) · **Category:** correctness
- **What:** `range = [start, start+4, end]` is a **three-element list literal**, not the arithmetic sequence `[start, start+4 .. end]`. The transfer address list is hardcoded to three entries regardless of register count. It works for exactly 3 registers (the only case the demos exercise) and is wrong otherwise.
- **Fix:** `range = [start, start+4 .. end]`. · **✅ Fixed on this branch** (both STM `:166` and LDM `:179`).

---

## 🟠 High — flags, shifts, branches, and round-trip breaks

### H1 — `ADC`/`SBC`/`RSC` C/V flags ignore the carry-in
- **Location:** `src/Handy/ALU.hs:67-90`, `:236-248` · **Category:** correctness
- **What:** the *value* folds in C correctly via `computeAdc`/`computeSbc`, but `setSRarith2`/`setSRarith3` recompute C and V from `a+b` alone (`isCarry`/`isOverflow` take no carry-in). At boundaries (`0xFFFFFFFF + 0 + 1`) the emitted carry/overflow is wrong — breaking exactly the multi-word arithmetic these instructions exist for.
- **Fix:** derive C/V from the actual three-input result (pass the carry-in into a dedicated setter, or compute from the 64-bit sum that includes it). · **✅ Fixed on this branch:** `ADC` now uses `setSRarith2c` (C = bit 32 of the `Word64` sum `a + b + carry_in`; V from the three-input signs) and `SBC`/`RSC` use `setSRarith3c` (C = `not borrow`, derived from the borrow-aware subtraction). `ADD`/`SUB`/`CMP`/`CMN` keep the carry-ignorant setters.

### H2 — Taken branches skip the instruction at the target
- **Location:** `src/Handy/CPU.hs:45-48` (`run`), `:108-120` (B/BL) · **Category:** correctness
- **What:** on a taken `B`/`BL`, `execute` sets PC and the wrapper flushes the pipeline, but `incPC` then **still runs**, leaving PC at `target+4`. The instruction at `target` is never fetched. `BX` deliberately compensates with a `-4` (`:128`) — the author knew about the interaction but applied the fix only to `BX`. The hand-written demo offsets are off-by-one in a way that exactly cancels this, so the demos appear to work while neither side is individually ARM-correct.
- **Fix:** do not `incPC` on the cycle a branch (or any PC write) is taken — or set the branch target to `T-4` so the unconditional `incPC` lands on `T` (the approach `BX` already uses). · **✅ Fixed on this branch:** `execute' (B …)` pre-subtracts 4 from the computed target (matching `BX`); `BL` inherits it via delegation, link register unaffected. **An adversarial review caught a follow-on bug:** the pipeline flush in `execute` was inferred from a PC value-delta, which the `-4` compensation collapses to zero exactly when the target is `current+12` (the skip-2 idiom) — so `B`/`BL`/`BX` now **flush the pipeline explicitly** when taken rather than relying on that delta. Verified across the full offset range and for forward/backward branches (tests H2, H2b, H2c).

### H3 — `TST`/`TEQ` discard the barrel-shifter carry-out
- **Location:** `src/Handy/ALU.hs:102-110` · **Category:** correctness
- **What:** both compute the shifter carry then pass the *original* status register into `computeArith`, so `TST`/`TEQ` with a shifted operand never update C. The other six logical ops thread `sr'` correctly — only these two regressed.
- **Fix:** pass the shifter-updated `sr'` (as `AND`/`ORR`/etc. do). · **✅ Fixed on this branch** (both `TST` and `TEQ`).

### H4 — `ASR #0` (= `ASR #32`) returns 0 instead of sign-extension
- **Location:** `src/Handy/ALU.hs:344-347` · **Category:** correctness
- **What:** the immediate `ASR`/`LSR` `degree == 0` branch returns `result = 0`. For `LSR #0`(=`#32`) the value 0 is right, but `ASR #0`(=`#32`) must return all-bits-of-bit-31 (`0` or `-1`). (Carry handling for the `#0` case is also conflated between the two.)
- **Fix:** handle `ASR #0` as `ASR #32` (sign-extend), distinct from `LSR #0`. · **✅ Fixed on this branch:** the `degree == 0` result is `(val \`shiftR\` 31) \`shiftR\` 1`, which is arithmetic for the `Int32` (ASR) instance and logical for the `Word32` (LSR) instance, so one polymorphic expression serves both without relying on shift-by-width semantics.

### H5 — `RRX` corrupts bit 30
- **Location:** `src/Handy/ALU.hs:365-370` · **Category:** correctness
- **What:** `result = c .|. (val \`shiftR\` 1)` on a *signed* `Int32` does an arithmetic shift, smearing the sign bit into bit 30 before the carry is OR'd into bit 31.
- **Fix:** perform RRX over `Word32` (logical shift), then place the old carry into bit 31. · **✅ Fixed on this branch:** since the function is polymorphic, the equivalent fix is to clear bit 31 of the (arithmetic) `shiftR 1` result before OR-ing in the carry — `c .|. ((val \`shiftR\` 1) .&. complement (bit 31))`.

### H6 — `ROR` by a register multiple of 32 → crash
- **Location:** `src/Handy/ALU.hs:376-385` (`computeRotateR`, `ArgR`) · **Category:** correctness
- **What:** the guard set covers `degree == 0` and `degree' > 0` but has no arm for `degree /= 0, degree' == 0` (i.e. a non-zero shift that is a multiple of 32) → non-exhaustive guard fall-through.
- **Fix:** add the `degree' == 0` (carry = bit 31, value unchanged) arm. · **✅ Fixed on this branch** (the `result` guard is now total: `degree' == 0 → val`, else `rotateR degree'`).

### H7 — `checkCondition` is missing `NV`
- **Location:** `src/Handy/ALU.hs:400-417` · **Category:** correctness
- **What:** no `NV` equation, so any instruction reaching `checkCondition` with `NV` crashes. `getCondition` can produce `NV`, and `NV` is otherwise repurposed by the decoder as `HALT`, but the gap is a latent crash.
- **Fix:** `checkCondition NV _ = False`. · **✅ Fixed on this branch.**

### H8 — `SMLAL`/`UMLAL` accumulate corrupts the high word
- **Location:** `src/Handy/ALU.hs:221-226` (`computeLongArithAccum`) · **Category:** correctness
- **What:** the 64-bit accumulator is recombined without masking the low 32 bits, so a low word with bit 31 set sign-extends into the high word.
- **Fix:** mask each half to 32 bits before recombining (`fromIntegral (x :: Word32)`). · **✅ Fixed on this branch.**

### H9 — `BX` discards the address mask
- **Location:** `src/Handy/CPU.hs:122-129` · **Category:** correctness
- **What:** it computes `Rm & 0xFFFFFFFE` into one register file and then overwrites that register with `Rm - 4` from the *original* value, so the alignment/Thumb-bit mask is thrown away.
- **Fix:** chain the two operations so the subtraction operates on the masked value. · **✅ Fixed on this branch:** the `SUB` now reads `ArgR PC` (the masked value just written) instead of the original `src`.

### H10 — `UMULL`/`UMLAL` never decode; `decodeUMLAL` builds `SMLAL`
- **Location:** `src/Handy/Decoder.hs:77` (chain), `:109-131` (dead decoders, wrong constructor at `:130`) · **Category:** correctness
- **What:** `decodeMultiply` chains only `MUL <|> MLA <|> SMULL <|> SMLAL`. `decodeUMULL`/`decodeUMLAL` exist but are never tried, so unsigned long multiplies silently fail to decode — and `decodeUMLAL` even constructs an `SMLAL`. They *encode* fine, so the round-trip is broken.
- **Fix:** add both to the alternative chain; correct `decodeUMLAL` to build `UMLAL`. · **✅ Fixed on this branch.**

### H11 — Register-shifted `AND`/`EOR`/`SUB`/`RSB` with `S=0` fail to decode
- **Location:** `src/Handy/Decoder.hs:310-321` (`decodeDataShiftReg`, `isDataProc`) · **Category:** correctness
- **What:** the `isDataProc` heuristic (bits 24/23/20) rejects register-shifted forms of the low opcodes when `S=0`, so they fall through to `JunkInstruction`.
- **Fix:** dispatch on the opcode field rather than the `isDataProc` bit heuristic. · **✅ Fixed on this branch:** the `isDataProc` gate was dropped from `decodeDataShiftReg`, so `makeInstruction`'s opcode dispatch (which already rejects S=0 forms of TST/TEQ/CMP/CMN) is the sole arbiter.

### H12 — `decodeMisc` (BX) is over-broad
- **Location:** `src/Handy/Decoder.hs:199-204` · **Category:** correctness
- **What:** it keys only on bits 24/21/4, so some `TEQ`/`CMN` register-shift encodings get mis-decoded as `BX`.
- **Fix:** match the full BX pattern (bits 27-4 = `0001 0010 1111 1111 1111 0001`). · **✅ Fixed on this branch:** `decodeMisc` now requires `word .&. 0x0FFFFFF0 == 0x012FFF10`, and the `BX` encoder emits the SBO bits (19:8) so it still round-trips. Register-shifted `TEQ`/`CMN`/`MOV`/`MVN` (opcodes 9/11/13/15) now decode correctly instead of as `BX`.

### H13 — Register-offset `LDR`/`STR` omit the I-bit (25)
- **Location:** `src/Handy/Encoder.hs:96-107` (`serialiseAddressingMode`, Reg forms) · **Category:** correctness
- **What:** register-offset addressing modes don't set bit 25, so they decode back as *immediate*-offset loads/stores.
- **Fix:** OR in `bit 25` for the `RegPreIndex`/`RegPostIndex` cases. · **✅ Fixed on this branch** — and the round-trip exposed a *matching decode bug*: the register-offset shift parsers (`decodeShift*Imm`) bailed out whenever `bit 25` was set, so a correctly-encoded register-offset load still decoded to `Junk`. That `bit 25` guard (dead code on the data-processing path, where instruction-type 0 forces it to 0) was removed, closing the round-trip end-to-end.

### H14 — `EA`/`FA`/`ED`/`FD` stack aliases encode without the L bit
- **Location:** `src/Handy/Encoder.hs:114-117` · **Category:** correctness
- **What:** the alias→`IA`/`IB`/`DA`/`DB` mapping is direction-only and ignores load-vs-store, so `LDMEA`/`STMEA` etc. emit the same P/U bits regardless of L.
- **Fix:** resolve stack aliases against the L bit (the `EA`/`ED`/`FA`/`FD` meaning differs for load vs store). · **✅ Fixed on this branch:** `serialiseAddresingModeMulti` now takes the L bit, and the `LDM`/`STM` serialisers no longer share a single direction-only mapping.

### H15 — `Show Instruction` is non-exhaustive (and poisons `Eq`)
- **Location:** `src/Handy/Instructions.hs:237-274` · **Category:** correctness
- **What:** no `show` clause for `UMULL`/`UMLAL` → crash. Because `Eq Instruction` is implemented *via* `show` (`:233`), the gap also breaks equality — which any round-trip test relies on.
- **Fix:** add the missing `show` clauses; replace the `show`-based `Eq` with a structural one. · **✅ Fixed on this branch:** `show` clauses for `UMULL`/`UMLAL` were added (so `show` is total and `Eq`-via-`show` no longer crashes on them). The `show`-based `Eq` itself is left in place (the round-trip tests rely on it and it is now total over every constructor).

### H16 — `isOverflow` subtraction path mishandles `INT_MIN`
- **Location:** `src/Handy/Util.hs:19-20`; subtraction call site `src/Handy/ALU.hs:245` · **Category:** correctness
- **What:** `isOverflow` is hardcoded for addition; the subtraction path calls `isOverflow a (negate b)`, and `negate (minBound :: Int32)` overflows back to `minBound`, giving the wrong V for `b = INT_MIN`.
- **Fix:** compute subtraction overflow directly (`signum a /= signum b && signum a /= signum result`) rather than via `negate`. · **✅ Fixed on this branch** via a new `isOverflowSub` helper — but implemented on the **sign bit** (`testBit 31`), not `signum`: `signum 0 = 0` is a third value that makes the `signum` form misfire when the minuend is 0 (e.g. `0 - 5` would falsely flag overflow).

### H17 — Register-specified `LSR`/`ASR`/`ROR` shifts decode as immediate shifts
- **Location:** `src/Handy/Decoder.hs:302-313` (`decodeDataShiftImm`) · **Category:** correctness · **Found by:** the new encode/decode round-trip property
- **What:** the `if word \`testBit\` 4 then empty else …` guard (bit 4 set = register-specified shift) covered only the *first* alternative of the immediate-shift chain — the `<|>` operators were dedented to the do-statement column, so GHC parsed it as `(if … else decodeShiftLImm) <|> decodeShiftRImm <|> …`. With bit 4 set, the remaining alternatives still ran and misread bits[11:7] (the shift *register* number, i.e. `Rs<<1`) as an immediate shift amount, so e.g. `MOV R2, R4, ASR R7` decoded as `MOV R2, R4, ASR #14`. Only `LSR`/`ASR`/`ROR` register shifts were affected: `LSL` register shifts have shift-type bits `00`, which the other alternatives reject anyway, so they fell through to `decodeDataShiftReg` correctly — which is exactly why the hand-written H11/H12 examples (both `LSL`) missed it.
- **Fix:** re-nest the entire `<|>` chain inside the `else` branch so the bit-4 guard gates all four immediate-shift parsers. · **✅ Fixed on this branch;** covered by the round-trip property over `Arbitrary Instruction`, which samples `LSL`/`LSR`/`ASR`/`ROR` register shifts uniformly (verified to 300k cases).

### H18 — `serialiseInstruction` is non-exhaustive on `JunkInstruction`
- **Location:** `src/Handy/Encoder.hs:173-332` · **Category:** correctness (latent) · **Found by:** adversarial verification of the test refactor
- **What:** `serialiseInstruction` had clauses for all 32 real constructors plus `HALT`, but none for `JunkInstruction`, so encoding one is a non-exhaustive-pattern crash. It is latent — the decoder produces `JunkInstruction` for unsupported words but nothing re-encodes decoder output, and the round-trip generator excludes it — but it is the same partial-catamorphism class as C4/H15/M12 and was a standing `-Wincomplete-patterns` warning.
- **Fix:** add `serialiseInstruction JunkInstruction = error "Cannot serialise JunkInstruction"`, mirroring `execute'`'s explicit refusal to run one. · **✅ Fixed on this branch;** pinned by regression test H18 and clears the Encoder warning.

### H19 — `serialiseShift` is non-exhaustive on a shifted immediate operand
- **Location:** `src/Handy/Encoder.hs:62-76` · **Category:** correctness (latent) · **Found by:** a standing `-Wincomplete-patterns` warning, fixed alongside the property-testing pass
- **What:** `serialiseShift` handled `(ArgC val) NoShift` and every `(ArgR reg) <shift>` form, but not `(ArgC val)` paired with a shift (`LSL`/`LSR`/`ASR`/`ROR`/`RRX`) — encoding such an operand is a non-exhaustive-pattern crash. It is malformed by construction: an ARM immediate carries no separate shift field (its rotation is folded into `serialiseImm`), so the decoder never emits it and the round-trip generator never produces it — the same impossible-combination class as H18, representable only because the GADT decouples `Argument a` from `ShiftOp b`.
- **Fix:** add a final `serialiseShift (ArgC _) _ = error "…immediate operand cannot carry a shift"` clause (after the `ArgC`/`NoShift` and all `ArgR` clauses), making the function total. · **✅ Fixed on this branch;** pinned by regression test H19 and clears the last Encoder `-Wincomplete-patterns` warning.

---

## 🟡 Medium — edge cases, partiality, design

| ID | Finding | Location |
|---|---|---|
| M1 | Register-specified shift amounts not masked to bits[7:0] · **✅ Fixed** (`.&. 0xFF` in `computeShiftL`/`computeShiftR`/`computeRotateR` `ArgR`) | `ALU.hs:327-356` |
| M2 | `ASR` by register amount > 32 clears C instead of setting it to bit 31 · **✅ Fixed** (carry = bit 31 for amount ≥ 32 when arithmetic) | `ALU.hs:350-356` |
| M3 | `computeShiftL`/`computeShiftR` (`ArgR`) guards fall through for negative register shift amounts · **✅ Fixed** (masking to unsigned `Rs[7:0]` makes the guards total) | `ALU.hs:327-333, 350-356` |
| M4 | `incPC` masks PC's low two bits → corrupts any instruction that writes PC | `CPU.hs:69-71` |
| M5 | Inconsistent PC compensation between `BX` (−4) and `B`/`BL` (none) — fragile pipeline-PC contract · **✅ Resolved** by the H2 fix (`B`/`BL`/`BX` now share the −4 compensation *and* flush explicitly); the implicit pipeline-PC contract is less fragile but still emergent | `CPU.hs:108-129` |
| M6 | Space leak: fully-lazy `Machine` record + lazy `modify` accumulate thunks in the hot `run` loop | `CPU.hs:24-48` |
| M7 | `serialiseReg` doesn't normalise `SP`/`LR`/`PC`/`None` aliases → overflows the 4-bit register field · **✅ Fixed** (subsumed by the M17 Enum fix: `fromEnum SP = 13` etc.) | `Encoder.hs:125-126` |
| M8 | `serialiseCondition` not masked to 4 bits; `HS`/`LO` (enum 16/17) corrupt the low word · **✅ Fixed** (normalise `HS`→`CS`/`LO`→`CC` and `.&. bitmask 4`) | `Encoder.hs:48-49` |
| M9 | `Eq Instruction` implemented via `show` — fragile and structurally unsound · *(not fixed; `show` is now total over every constructor so the equality is at least no longer partial — see H15)* | `Instructions.hs:233-235` |
| M10 | `show` for `LDM`/`STM` uses `init`/`last` → crash on an empty register list · **✅ Fixed** (`intercalate ", " . map show`) | `Instructions.hs:273-274` |
| M11 | `HS`/`LO` condition aliases serialise to the wrong opcode nibble via derived `Enum` values · **✅ Fixed** (same `serialiseCondition` normalisation as M8) | `Instructions.hs:39-57` |
| M12 | `getCondition` is non-exhaustive on `UMULL`/`UMLAL` — and, as the new totality property revealed, on the whole `LDR`/`LDRB`/`STR`/`STRB`/`LDM`/`STM` family too (the first fix added only the multiplies) · **✅ Fixed** (all clauses added; now total over every constructor) | `Instructions.hs:80-113` |
| M13 | `getCondition` returns `undefined` for `HALT`/`JunkInstruction` · **✅ Fixed** (both return `AL`) | `Instructions.hs:103-104` |
| M14 | Memory layout is big-endian, contrary to ARM7TDMI's conventional little-endian byte order | `Memory.hs:16-41` |
| M15 | No alignment handling / rotation for unaligned word/halfword access | `Memory.hs:16-24` |
| M16 | No banked registers — processor modes and exceptions cannot be modelled | `Registers.hs:53-70` |
| M17 | `deriving Enum` on `Register` is semantically broken due to the alias and `None` constructors · **✅ Fixed** (hand-written `Enum`: `SP`/`LR`/`PC` alias 13/14/15, `toEnum` yields numeric registers) | `Registers.hs:31-51` |

(Build/test mediums — *cabal pins to a 2013 toolchain*, *no test-suite stanza*, *missing round-trip property*, *no per-instruction unit tests* — are addressed directly by this branch; see *Remediation on this branch*.)

---

## ⚪ Low — hygiene, docs, scope-limited correctness

| ID | Finding | Location |
|---|---|---|
| L1 | `octetToWord` silently corrupts inputs whose byte length is not a multiple of 4 · **✅ Fixed** (guarded: a non-multiple-of-4 image is now a hard `error` instead of silent truncation) | `Main.hs:53-58` |
| L2 | `main` uses partial `head` on argv with no usage/error message · **✅ Fixed** (argv is matched with `case`; the no-argument path prints `usage: handy <program.bin>` to stderr and `exitFailure`s) | `Main.hs:62-64` |
| L3 | `computeStartEnd`/`updateReg` are non-exhaustive for `EA`/`FA`/`ED`/`FD` — **latent**: the decoder never emits these aliases (it normalises to `IA`/`IB`/`DA`/`DB`), so the crash is reachable only by constructing instructions directly in Haskell (as the GHCi `testProg6` does) · **✅ Fixed** (`resolveMultiMode` resolves the aliases against the L bit at the `LDM`/`STM` call site, so those functions only ever see the four canonical modes; an explicit `_ -> error` catch-all in each now also makes them `-Wincomplete-patterns`-clean) | `CPU.hs:203-215` |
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
| S7 | `LDM`/`STM` don't enforce lowest-register ↔ lowest-address for decreasing modes · **✅ Fixed** (`sortOn fromEnum` before zipping with the ascending address range) | `CPU.hs:164-182` |
| S8 | `STM` stores the unadjusted PC value when `R15` is in the register list · **✅ Fixed** (stores visible-PC + 4 = the ARM7TDMI `PC+12`) | `CPU.hs:166` |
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

This branch (`review/audit-and-test-suite`):

1. **Modernise the build** (`Handy.cabal`): introduces a `library` stanza exposing the `Handy.*` modules (fixing **S13**), moves the executable to `app/Main.hs`, updates all dependency bounds to a current toolchain (fixing the 2013-pins build blocker), adds a `test-suite` stanza, and turns on `-Wall -Wincomplete-patterns` (without `-Werror`, so partiality warnings were surfaced as non-fatal during remediation — all have since been eliminated, see item 7).
2. **Add a test suite** (`test/Spec.hs`, `tasty`): correct-behaviour assertions for the parts that work, plus a regression test per critical/high defect. Test names carry the finding IDs (`C1`, `H3`, …) used in this document. These started life as `expectFailBecause` tests — green while the bug was present, red the moment it was fixed — a self-policing record that forced each fix to be reclassified.
3. **Refresh stale docs** (`README.md`, `todo.md`, `problems.md`) to match reality (fixing **L8**, **L9**).
4. **Fix every tested defect** (the goal the `expectFail` design was built to drive). The five criticals (C1–C5) and the high-severity findings **H3, H4, H5, H6, H7, H8, H9, H10, H11, H13, H14, H16** are corrected in the emulator source, and their tests reclassified from `expectFailBecause` into the ordinary-passing **"Fixed defects (regression tests)"** group. Two fixes went beyond the one-line suggestion above: **H13** also required removing a `bit 25` guard in the decoder's shift parsers (a matching decode-side bug that made register-offset loads undecodable), and **H16** is implemented on the sign bit rather than `signum` (which misfires for a zero minuend).
5. **Fix the remaining tested findings (second pass).** Every defect that had been pinned as an `expectFailBecause` "present defect" has now also been fixed, and its test moved into the passing **"Additional findings — now fixed (regression tests)"** group: **H1, H2, H12, H15, M1, M2, M3, M7, M8, M10, M11, M12, M13, M17, L3, S7, S8** (and **M5** is resolved as a consequence of H2). Several collapsed to shared root causes: **M7** is subsumed by the **M17** `Register` Enum fix, and **M8/M11** are a single `serialiseCondition` change. The H12 fix also made the `BX` encoding canonical (SBO bits), now pinned by a dedicated round-trip test. An adversarial verification pass over these fixes confirmed the ALU-flag, shift, block-transfer and encode/decode changes are ARM-correct, and caught a pipeline-flush regression in the H2 fix (now fixed and covered by tests H2b/H2c). That pass brought the suite to **77 tests**, all genuine passes (a subsequent property-testing pass — item 6 — refactored this to **62**).
   - **Characterisations / scope boundaries — passing:** L5, L7, S1, S2, S3, S4, S11, S14, plus **M4** and **M15**. M4 (incPC word-aligns PC) and M15 (unaligned `getWord` is an unrotated big-endian straddling read) are endianness/alignment-dependent and arguably defensible, so they *pin current behaviour* rather than assert a contested "correct" value. The rest document scope-gap boundaries (e.g. an SWI/MSR/LDRH word currently decodes to Junk; an NV word decodes to HALT).
   - **Not unit-testable (noted only):** M6 (space leak), M9 (Eq-via-show — `show` is now total so equality is no longer partial, but the structural-soundness concern stands), M14 (big-endian by design), M16 (banked registers), L1/L2 (**✅ fixed** on this branch and manually verified — a no-argument run prints usage and exits 1, a 3-byte image errors — but `app/Main.hs` is not importable, so they carry no automated test), L4 (CPSR bit coverage — design), S5/S6 (instructions/coprocessor absent — no constructor to exercise), S9 (R15-load pipeline refill), S10 (big-endian fetch — design), S12 (needs a reference implementation). L6 (`chunkWord32` "dead code") is in fact exercised by the test harness now. L8/L9/S13 were already addressed on this branch.
6. **Add property-based tests and factor out the redundant examples.** Six `tasty-quickcheck` properties now carry the load that ~23 single-value examples used to: an encode/decode round-trip over an `Arbitrary Instruction` generator that emits only the decoder's *canonical* forms (subsuming MOV/B/BX and H10–H13); `show` and `getCondition` totality (H15/M10/M12/M13); the `checkCondition` ARMv4T spec across all 18 conditions × all flag states (the seven condition examples + H7); and `isCarry`/`isOverflow` against Integer-arithmetic reference specs (C3 + the overflow examples). The redundant examples were deleted; the non-identity canonicalisation cases (H14, M7, M8, M11, S14) and scope/characterisation cases (S1–S3, S11, C4, M15, M17) were kept because the properties don't subsume them. The suite is now **62 tests** (56 examples + 6 properties), all green; the four headline properties were additionally run to 300,000 cases each. This pass paid for itself by finding two real defects no example had reached — **H17** (register-shifted `LSR`/`ASR`/`ROR` mis-decoded as immediate shifts) and **H18** (`serialiseInstruction` partial on `JunkInstruction`) — and by revealing that the **M12** `getCondition` fix had been incomplete (the load/store/block family was still missing). A four-lens adversarial workflow (decoder-fix correctness, partial-function audit, redundancy soundness, generator completeness) confirmed the fixes are correct, no coverage was lost in the removals, and the generator is sound (only canonical forms) and complete (every instruction family). A follow-up then closed the last encoder partiality — **H19** (`serialiseShift` non-exhaustive on a shifted immediate operand) — leaving `Encoder.hs` `-Wincomplete-patterns`-clean.
7. **Close the generator gap and reach a zero-warning build.** Two follow-ups after the property pass: (a) the round-trip generator now emits **rotated immediates** (an 8-bit value rotated right by an even amount), not just bare 0–255 constants, so the encode/decode property exercises the `makeImm`/`serialiseImm` rotation path it previously skipped; and (b) **L1/L2** were fixed in `app/Main.hs` (guarded `octetToWord`, `case`-matched argv with a usage message and `exitFailure`). With those done, the last six `-Wincomplete-patterns` warnings were eliminated, so the whole project — library, executable, and test suite — now compiles **warning-clean** under `-Wall -Wincomplete-patterns`: the `getS` and `computeStartEnd`/`updateReg` non-exhaustive matches gained explicit unreachable-`error` catch-alls (call-graph-confirmed dead, and behaviour-neutral since a non-exhaustive match already crashes if reached), the `computeRotateR` carry guard's `degree' > 0` became `otherwise` (provably identical, as `degree' ∈ [0,31]` and the `== 0` case is handled above), and two `Int32`-overflowing literals (`0xFFFFFFFC`, `0xFFFFFFFE`) became `complement 3`/`complement 1` (bit-identical two's-complement patterns, pinned by tests **M4** and **H9**). All **62** tests stay green.

Running the suite:

```bash
cabal test                 # or: cabal run handy-tests
```

A green run now means "all known-correct behaviour holds **and** every documented defect with a test has been fixed and stays fixed." If a future change reintroduces one of the fixed defects, its regression test turns red.
