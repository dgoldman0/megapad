<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Megapad full floating point: plan

**Started:** 2026-09-29

**Status:** Phases 1–5 complete. Decisions D1–D18 were confirmed on
2026-09-29 and are recorded in `docs/floating-point.md`, the normative
floating-point specification. Every FP16, BF16, FP32, and FP64 tile
operation the spec defines outside Phases 6–8 (element-wise operations,
reductions, dot products, and TACC formats) gives the same bit-exact result
in all four backends. Phase 6 (conversions and compares) is next.

**Branch:** `feature/megapad-fp64`

**Isolated worktree:** `../megapad-fp64`, a sibling of the main checkout, so
this work does not disturb the simulator speed work on `main`.

**Base:** `0cfece4`

## 1. Purpose

MegaPad gains complete IEEE 754 floating point:

- FP32 and FP64 tile formats beside FP16 and BF16;
- a scalar FP32/FP64 unit in the CPU that works directly on the 64-bit GPRs;
- one bit-exact definition of every floating-point result, shared by the
  Python emulator, the native accelerator, the hosted simulator, and the RTL.

Data analysis and numerically sensitive scientific code need binary64. FP32
gives 16 tile lanes and covers most bulk work. Today Akashic has FP16 on the
tile engine and a pure-software binary32 library that is not IEEE-exact.

The third goal comes first. Adding FP64 on top of backends that already
disagree about FP16 results would produce FP64 results that also disagree,
which defeats the purpose.

## 2. Current state (surveyed 2026-09-29)

### 2.1 Structural fit

The report that proposed this work is right about the structure:

- tiles are 512 bits, which is exactly 16 binary32 or 8 binary64 lanes;
- GPRs are 64 bits and hold a raw binary64 value exactly;
- the TACC bank is 2,048 bits, so 8 or 16 binary64 accumulator lanes fit;
- TMODE `EW` codes 6 and 7 are unassigned, and TMODE bit 3 is reserved and
  unread by every backend;
- `rtl/core/mp64_fp_exact.v` already provides bit-exact binary32 decode,
  RNE rounding, addition, and exact-product feedback, with full subnormal
  support and canonical NaN.

There are seven physical tile engines: four private to full cores and three
shared by the microcore clusters (`rtl/soc/mp64_soc.v:1310`,
`rtl/core/mp64_cluster.v:2207`).

### 2.2 Floating-point results differ between backends

| Behaviour | Python emulator | Native C++ | Hosted simulator | RTL |
|---|---|---|---|---|
| FP SUM, SUMSQ | host `sum()`, which is compensated summation in CPython 3.12+ and so depends on the interpreter version | falls back to Python; the unused C++ body is sequential binary32 | host `sum()` | balanced pairwise binary32 tree |
| FP DOT, DOTACC | sequential binary64 loop, one pack | sequential binary64 loop, one pack | sequential binary64 | same binary32 tree; DOTACC uses the level-3 subtrees |
| TMAC, TFMA | binary64 `a*b+c`, then binary32, then FP16 (not fused) | binary32 `float` arithmetic, possibly contracted by the compiler | binary64 `a*b+c` | FP16 multiply, then a separate FP16 add (two roundings) |
| TALU add/mul | binary64, then binary32, then FP16 | binary32 | binary64 | `mp64_fp16_alu` |
| Subnormal results | encoded, but the largest-subnormal carry is lost (`0x0017*0x5190` gives `0x0000`, not `0x0400`) | same bug | same bug, pinned by a test | MUL flushes subnormals to zero; FP32-to-FP16 narrowing flushes too |
| BF16 add/mul rounding | RNE via binary32 staging | RNE via binary32 staging | as Python | appears to truncate (rounds at the wrong bit) |
| FP MIN/MAX with ACC_ACC | ignores ACC_ACC | as Python | ignores ACC_ACC | adds the result to ACC0 |
| ACC1-3 after FP DOT/SUM | cleared | cleared | cleared | kept on ACC_ACC |
| EW 6/7 | treated as BF16 | treated as BF16, without the overflow preflight | rejected | treated as FP16; broadcast operand becomes 0; lane-shape paths use 32/64-bit lanes |

The FP16 encoder also stages every value through binary32 first, so it rounds
twice. No backend implements a correctly rounded fused multiply-add for any
format.

Sources: `emulator/megapad64.py:244-381, 4401-4790`;
`emulator/accel/mp64_accel.cpp:7773-7912, 9370-9945`;
`simulator/tile.py:386-738`; `shared/fp.py`;
`rtl/gpu/mp64_tile.v:280-285, 799-813, 1070-1452, 2543-2567, 3126-3136`;
`rtl/core/mp64_fp16_alu.v:258-367`. The current documents record part of this
in `docs/tile-engine.md:473-496` and `docs/simulator-contract.md:756-775`.
`docs/chip-math-update-handoff.md:1937-1968` already names reconciliation as an
open production item that must be closed before parity is claimed.

### 2.3 Oracles and tests

- The only exact integer oracle is in the emulator
  (`_decode_ieee_exact`, `_round_shift_rne`, `_round_exact_to_fp32`,
  `_tacc_fp32_add_product`, `emulator/megapad64.py:383-518`). Only TAMAC and
  the RTL vector generators use it. Its decoder is already parametric in
  exponent and fraction width.
- Host-float conversion code exists in three copies: `shared/fp.py`,
  `emulator/megapad64.py`, and `mp64_accel.cpp`.
- RTL is checked against golden vectors generated by the emulator
  (`rtl/sim/gen_fp_exact_vectors.py`, `gen_tamac_fp_vectors.py`). The legacy
  FP TALU/TMUL/TRED paths have no generated vectors, only a few hand-written
  cases in `tb_tile.v`. `mp64_fp16_alu.v` has no bench of its own.
- These tests pin current backend-specific behaviour and will change:
  `tests/test_native_mex_oracle.py:1872, 1903, 1935-1990`;
  `tests/simulator/test_kdos_buffer_fp.py:249, 277`;
  `tests/test_fp_formats.py:150-170`;
  `tests/simulator/test_kdos_buffer_tile.py:276-283`.
- `tests/test_megapad64.py::test_tile_fp` uses a `check()` helper that never
  asserts, so its failures do not fail the suite.

### 2.4 Encoding space

- All 16 primary opcode families are full. Scalar FP needs an F-prefix
  engine. F7 and FC-FF are unassigned.
- Unassigned F-prefixes currently latch as a general modifier and do not trap.
  RTL derives the REX register bits from any modifier value
  (`rtl/core/mp64_cpu.v:202-204`), so an unassigned prefix in front of an
  ordinary instruction silently changes its registers in RTL only.
- Extended tile space: `F8 E0` (extended TALU) uses functions 0-3 and leaves
  4-7 free. `F8 E1` and `F8 E2` are unassigned. `F8 E3 07` is reserved for a
  future narrowed TACC store (`docs/chip-math-update-handoff.md:2482`).
- TACC_STATUS packs `FORMAT_EW` in `[7:5]`, `FORMAT_SIGNED` in `[8]`, and
  `FORCE_PENDING` in `[9]`. A 4-bit format code does not fit without moving
  fields.
- The FLAGS register is `[S I G P V N C Z]`. No FP exception flags exist
  anywhere. Free CSR addresses include `0x0D-0x0F` and `0x26-0x2F`.

### 2.5 Software consumers

- BIOS: `FP16-MODE`, `BF16-MODE`, the tile words, and the TACC words.
- KDOS: `F.SUM`, `F.DOT`, `F.SUMSQ`, `F.ADD`, `F.MUL`, `BF.SUM`, `BF.DOT` and
  the `kf*` kernels (`kdos.f:3174-3280, 3654-3670`). They chain tiles with
  ACC_ACC, so they depend on the inter-tile rounding rule.
- Akashic: `math/fp16.f` and `fp16-ext.f` (scalar FP16 through tile lane 0,
  required by about 35 files); `math/fp32.f` (software binary32, required by
  audio, statistics, LEL, and the state tree); `math/simd.f` mode words. No
  Akashic code writes EW 6 or 7 or uses FP64.

## 3. Design rules for this work

1. **One definition, four implementations.** Every floating-point result is
   defined by an exact reference. Host evaluation order is never the
   definition.
2. **The exact reference is integer based.** A fast path may use host binary64
   only where it is provably identical to the exact result:
   - binary64 add, subtract, multiply, divide, and square root on the host are
     correctly rounded;
   - binary32 and narrower add, subtract, multiply, divide, and square root
     computed in binary64 and then rounded once to the target are correctly
     rounded, because 53 ≥ 2p + 2 for p ≤ 24;
   - binary64 FMA through Python 3.13 `math.fma` or C++ `std::fma` is
     correctly rounded.

   A narrower FMA done through binary64 can round twice, so it must use the
   exact path or an error-free transformation. The oracle test suite checks
   every fast path against the exact path. This is a speed-up that removes
   only provably redundant work.
3. **Native C++ is built with `-ffp-contract=off`.** Where it uses host
   floating point, it follows the same provable fast-path rules.
4. **No legacy preservation.** The project is unreleased. The FP16 PACK/BF16
   swap, the host-`sum` order, the old TACC_STATUS packing, and `shared/fp.py`
   are replaced, not kept beside the new code.
5. **The RTL describes the chip we want.** Physical unit counts are ordinary
   build parameters. FPGA board fit is not a design gate.

## 4. Decisions (confirmed 2026-09-29)

Every recommendation below was confirmed, including changing integer
MIN/MAX under ACC_ACC. `docs/floating-point.md` is the normative record.
Where it adds detail or refines a decision, it wins. Writing it produced
these refinements:

- **D8.** The cycle table is fixed in §10 of the spec. Divide and
  square-root latencies are fixed as data-independent constants by the phase
  that chooses their algorithm (Phase 7 for scalar, Phase 8 for tiles).
- **D9.** `TCVT` converts a contiguous region rather than a
  `TSRC0`/`TSRC1` pair. Widening by ratio `k` writes `k` tiles from `TDST`,
  and narrowing reads `k` tiles from `TSRC0`, so every source lane is
  converted for any width ratio. Only SS=0 is legal. Integer-to-integer and
  same-format conversions trap, because PACK/UNPACK cover the integer cases.
- **D10.** VSEL is unfinished in every backend today, and the backends
  disagree: Python and native return A, while RTL returns `msb(B) ? A : 0`.
  The spec defines it as `msb(M) ? A : B`, with M the old `[TDST]`. It is
  built in Phase 6 with `TCMP`.
- **D12.** Opcode numbers are assigned in spec §8.3. Static rounding modes
  are encoded in the low three bits of the FRND and FCVT-to-integer
  opcodes.
- **D15.** `FPCSR` is CSR `0x0D`.
- **D17.** The converted immediate is operand A and the tile is operand B, as
  the existing docs and Python already arrange integer splats.

**D1. TMODE.** `EW` becomes a 4-bit field in `[3:0]`, taking the reserved
bit 3.

| EW | Format | Lanes |
|---:|---|---:|
| 0 | U8/S8 | 64 |
| 1 | U16/S16 | 32 |
| 2 | U32/S32 | 16 |
| 3 | U64/S64 | 8 |
| 4 | FP16 | 32 |
| 5 | BF16 | 32 |
| 6 | FP32 | 16 |
| 7 | FP64 | 8 |
| 8-15 | reserved | — |

Bits `[4]`, `[5]`, and `[6]` keep their meanings. Bit 7 and bits above 7 stay
reserved for later growth.

- Any tile operation in a reserved format traps `IVEC_ILLEGAL_OP` before it
  touches memory.
- TMODE is 8 bits wide in every backend. Writes keep `[6:0]`; reserved bits
  read as zero. TCTRL gets the same rule for its defined bits.

**D2. TACC_STATUS repack.** Fields become:

| Bits | Field |
|---|---|
| `[8:5]` | `FORMAT_EW` |
| `[9]` | `FORMAT_SIGNED` |
| `[10]` | `FORCE_PENDING` |
| `[20:16]` | `OWNER` (unchanged) |

The other bits are unchanged.

**D3. Accumulation format.** `A(FP16) = A(BF16) = binary32` and
`A(FP32) = A(FP64) = binary64`.

- Legacy-ACC floating results are one `A` value in ACC0, zero-extended when it
  is binary32.
- FP32 DOT/SUM/SUMSQ therefore publish binary64.

**D4. Canonical reduction.** The existing RTL tree becomes the definition for
every float format.

- Leaves are the lanes widened exactly to `A`, or for DOT and SUMSQ each
  product rounded once to `A`. The product is exact for FP16 and FP32 inputs.
  It is rounded for BF16 at the binary32 range limits, and for FP64.
- Leaves are summed pairwise in lane order, (0,1), (2,3), …, then level by
  level, with one RNE rounding at every node.
- DOTACC chunk `k` is the subtree over its quarter of the lanes.
- With ACC_ACC, the result is `RN_A(ACC0 + tree)`. When ACC_ZERO is set, the
  tree result is written directly with no add, so a -0 result survives.
- Floating DOT, SUM, SUMSQ, and L1 always clear ACC1-3.
- MIN and MAX with ACC_ACC keep a running minimum or maximum against ACC0.
  Integer TRED MIN/MAX currently add under ACC_ACC
  (`emulator/megapad64.py:4876-4879`), which is not useful, so they change to
  a running minimum or maximum as well (confirmed).

**D5. NaN, zero, and subnormals.**

- Every arithmetic NaN result is the positive canonical quiet NaN of its
  format: `0x7E00`, `0x7FC0`, `0x7FC00000`, or `0x7FF8000000000000`.
- ABS, AND, OR, XOR, VSEL, SHUFFLE, and moves are raw bit operations and keep
  payloads.
- Subnormals are supported everywhere, with no flush-to-zero.
- TALU MIN/MAX propagate NaN and order -0 below +0 (IEEE 754-2019 `minimum`
  and `maximum`).
- TRED MIN/MAX/MINIDX/MAXIDX skip NaN lanes. An all-NaN tile gives the
  canonical NaN. Ties go to the lowest index.

**D6. Fused operations.** TFMA and TMAC round exactly once in every float
format. The existing unfused FP16 paths are replaced.

**D7. Physical datapath.** A new multi-format FMA unit computes one binary64
FMA, or two binary32 FMAs in split mode.

- Each engine has `P` units. `P` is an RTL parameter, and the production
  chip uses `P = 2`, so an FP32 or FP64 element-wise operation takes 4
  arithmetic beats.
- Reductions schedule the canonical tree over those units. The order never
  depends on `P`.
- FP16/BF16 keep 32 parallel lanes, but the lane unit is rewritten as a
  correct fused FP16/BF16 unit, replacing `mp64_fp16_alu`.
- The alternative is to route FP16/BF16 through the shared FMA units. That is
  smaller hardware, but half-precision ops become about 4x slower, and Akashic
  audio depends on them.

**D8. Timing model.** The emulator's cycle costs for FP32/FP64 come from the
`P = 2` schedule and are held in one shared constant table. Phase 1 fixes the
numbers. The strict-cycle transport charges beats exactly as for existing tile
operations.

**D9. Conversions.**

- **The TCVT instruction.** A new instruction, `TCVT` (`F8 E0`, function 6),
  converts from `TMODE.EW` to a target format held in function byte bits
  `[7:4]`, for any pair of formats, integer or float.
- **Widening and narrowing.** Widening writes `TDST` and `TDST+64`, as WMUL
  does. Narrowing reads `TSRC0` for the low lanes and `TSRC1` for the high
  lanes into one `TDST`.
- **Rounding.**
  - Float-to-float and int-to-float conversions round RNE.
  - Float-to-int truncates toward zero when TMODE bit 6 is 0 and rounds RNE
    when it is 1, reusing the existing rounding bit.
  - Out-of-range values saturate, and NaN converts to 0.
- **Float PACK and UNPACK are removed.** They trap in float formats, and
  integer PACK and UNPACK are unchanged.

**D10. Compare to mask.** A new instruction, `TCMP` (`F8 E0`, function 7),
writes an all-ones or all-zero lane mask for use with VSEL. The predicate is in
the function byte (EQ, NE, LT, LE, UNORD, …), and signed mode is used in
integer formats. It is recommended because filtering and masking are basic to
data analysis. It is optional.

**D11. Tile divide and square root.** `TDIV` and `TSQRT` (`F8 E0`, functions 4
and 5) are correctly rounded and defined only in float formats; integer formats
trap. They were planned to run iteratively in the FMA units. Phase 8 instead
runs them on dedicated digit-recurrence units, the same design as the scalar
engine's FDIV and FSQRT: the recurrence gives exact results without a seed
table or a final correction step, its latency is fixed, and one unit design
serves both engines.

**D12. Scalar FP encoding.** A new self-contained engine prefix, `FC`:

- `FC op DR` is 3 bytes, where `DR` is `[Rd:4][Rs:4]` as in EXT.STRING;
- the three-operand forms are `FC op DR T` (4 bytes), where `T[4:0]` names
  `Rt` directly;
- a REX prefix extends Rd and Rs as for the other engines;
- the `op` byte is `[7:6]` format (00 FP32, 01 FP64, 10/11 reserved) and
  `[5:0]` operation;
- undefined operations trap;
- in the same decoder change, F7 and FD-FF become illegal instead of
  latching as silent modifiers.

The operations are:

- add, subtract, multiply, divide, square root;
- FMA (`Rd ← Rs×Rt + Rd`) and FMS (`Rd ← Rd − Rs×Rt`);
- minimum and maximum;
- compare to flags (`FCMP`);
- the Forth-style flag producers `FEQ`, `FLT`, and `FLE` (Rd ← -1 or 0);
- classify;
- round to integral with a static or dynamic rounding mode;
- conversions: int64/uint64 to and from float, FP32 to and from FP64, and
  FP32/FP64 to and from FP16 and BF16.

Sign operations use the integer ALU. Phase 1 assigns the opcode numbers.

**D13. Scalar values in GPRs.** A binary64 value uses the whole register.
A binary32 value uses the low 32 bits; results zero the upper 32 bits and
inputs ignore them.

**D14. FCMP flags.** Z = equal, G = greater, N = less, V = unordered, C = 0.
The existing EQ, NE, GT, MI, PL, VS, and VC branches then work unchanged.
`LE` is true for unordered operands, so code that must treat NaN specially
tests VS first; `FLE` gives the exact predicate.

**D15. FP control and status.** A new CSR, `FPCSR` (proposed `0x0D`), is
private per core; microcores keep shadows. Its fields are:

- `RM[2:0]`: RNE, RTZ, RDN, RUP, RMM;
- sticky flags `[8:4]`: NV, DZ, OF, UF, NX.

Scalar operations honour `RM` and set the flags. FP exceptions never trap,
which is the IEEE default. Tile operations are RNE-only and set no flags in
this plan. Tile flags can be added later as an OR of lane flags into the
issuing core's `FPCSR`.

**D16. Microcores.** Scalar FP uses one cluster-shared FP unit per cluster,
reached through the same request/done port pattern as MUL/DIV
(`rtl/core/mp64_cluster.v:777-804`), at +3 cycles. This keeps all 16 cores on
one ISA, as MEX already is. The alternative is to trap, like the microcore
Tier-2 bitfield operations.

**D17. Broadcast and immediate operands in float formats.**

- Broadcast uses the low 32 bits of Rn for FP32, all 64 bits for FP64, and
  the low 16 bits for FP16 and BF16.
- For `imm8` splat, the recommendation is to convert the unsigned
  immediate exactly to the lane format.

**D18. Lane shape.** In float formats, SHUFFLE, RROT, TRANS, POPCNT, and VSEL
use the format's real lane width: 16 bits for FP16/BF16, 32 for FP32, 64 for
FP64. VSHR, VSHL, and VCLZ trap in float formats.

## 5. Phases

Each phase ends with a commit that has a full multi-paragraph message. A phase
may land in several commits, one per coherent green slice.

### Phase 1 — Specification (complete)

- **Normative specification.** Added `docs/floating-point.md`. It covers
  formats, general rules, the canonical tree, per-operation tables, the new
  extended tile operations, TACC float formats, the `FC` engine, `FPCSR`,
  the timing model, the BIOS words, and an implementation status table.
- **`docs/tile-engine.md`.** Updated with the 4-bit TMODE, the new extended
  operations, a floating-point summary, and the TACC tables and status
  layout. The current-behaviour record stays under "Current implementation
  status" until Phase 2.
- **`docs/isa-reference.md`.** Updated with FLAGS/FCMP, the MEX float note,
  the extended operations, the TACC status and formats, the EXT prefix table
  (`FC`; F7 and FD–FF illegal), the new EXT.FP section, the condition-code
  note, and `FPCSR` in the CSR map.
- **`docs/extended-tpu-spec.md`.** Updated the status row, the EW table, and
  §3.2, which is now superseded. The stale §8 encoding table is corrected.
- **`docs/simulator-contract.md`.** The FP compatibility paragraph is marked
  as superseded, to be removed when Phase 2 lands.

### Phase 2 — Exact oracle and FP16/BF16 unification

This phase fixes the existing divergence before any new format is added.

Progress:

- **Exact reference.** `shared/ieee_fp.py` and `tests/test_ieee_fp.py` are
  done.
- **Python emulator, hosted simulator, and native accelerator.** These are
  done. `shared/tile_float.py` holds the tile-shaped float values both Python
  backends call, and the native accelerator reproduces them with integer
  rounding and a round-to-odd two-sum. A seeded differential test now covers
  every FP16/BF16 tile operation, every accumulator control, and the
  broadcast, immediate, and in-place forms, and it requires native dispatch.
  FP TAMAC is native too.
- **Folded in.** The FP16/BF16 immediate-operand rule (D17) was done here
  rather than in Phase 4. EW 6 and 7 now trap in the emulator ahead of
  Phase 3.
- **RTL.** Done. `rtl/core/mp64_fp_half.v` replaces `mp64_fp16_alu.v`. Each
  lane computes through the verified binary32 exact modules: add, subtract,
  and multiply round to binary32 and then once more, and FMA/MAC uses a new
  round-to-odd binary32 sum. A correct binary32→FP16/BF16 narrowing is
  added. The changes also cover:
  - the MIN/MAX winner is widened exactly and gives the canonical NaN;
  - L1 is a float reduction;
  - MIN/MAX under ACC_ACC, float and integer, keep a running extreme;
  - floating ACC_ACC clears ACC1–3;
  - the float immediate is converted exactly;
  - FP16/BF16 SHUFFLE, RROT, and extended TALU use 16-bit lanes.

  `rtl/sim/gen_tile_fp_vectors.py` generates 656 golden vectors from the
  Python emulator, and `tb_tile_fp.v` replays them in `make -C rtl/sim tile`.
  All pass, along with the tile, TACC, cluster, and SoC benches and SoC
  elaboration.
- **Regression gate.** The hosted simulator changed, so the canonical
  physical Desktop journey ran once. It used
  `akashic/local_testing/physical_desktop_acceptance.py` with Akashic
  `f2f06799` and this branch at `1471dbb`, after merging `main` for the
  viewer code that Akashic now imports. It passed in 199 s, with a peak
  aggregate RSS of 531 MB, clean trees, and the native simulator executor.

1. **Shared exact module.** `shared/ieee_fp.py` covers binary16, bfloat16,
   binary32, and binary64. It provides:
   - decode and classify;
   - round-once from an exact `(sign, significand, exponent)` to any format,
     with RNE and, for scalar use, the other rounding modes;
   - add, subtract, multiply, FMA, divide, square root, conversions, min/max,
     compare, and the canonical tree.

   It replaces `shared/fp.py`, the conversion copies in
   `emulator/megapad64.py`, and the TAMAC-only oracle there.
2. **Oracle tests.** Named hard cases cover:
   - ties at every boundary, including the subnormal-to-normal carry;
   - overflow to infinity;
   - signed zero from cancellation;
   - NaN and infinity combinations, including `0 × ∞`;
   - BF16 range limits.

   Seeded random sweeps compare every fast path with the exact path. Where
   an independent check is useful, one is added (for example against
   `numpy` float32/float64 in the test environment only).
3. **Emulator and hosted simulator.** Move FP16/BF16 TALU, TMUL, and TRED onto
   the module. This covers:
   - the canonical tree;
   - fused TMAC and TFMA;
   - the ACC_ACC, ACC_ZERO, and ACC1-3 rules;
   - MIN/MAX under ACC_ACC;
   - the FP16 carry fix.

   Remove the `_exec_mex_direct` duplicate FP branches if they are not
   needed. Make `test_tile_fp` assert.
4. **Native C++.** Make SUM/SUMSQ native and bit-exact, keep fallbacks only
   for cases that are truly rare, and build with contraction off. Port FP TAMAC
   natively only if it is cheap; the Python fallback is correct.
5. **RTL.**
   - Replace `mp64_fp16_alu` with an IEEE-correct fused FP16/BF16 lane unit
     built from format-generic pieces factored out of `mp64_fp_exact.v`.
   - Apply the ACC rules and the MIN/MAX fix in `mp64_tile.v`.
   - Add a generator for FP16/BF16 TALU/TMUL/TRED golden vectors from the
     oracle, a bench for the new lane unit, and regeneration checks in
     `rtl/sim/Makefile`.
6. **Tests and docs.** Update the pinned tests listed in §2.3 to the new
   definition. Close non-determinism audit items H-2 (already fixed but not
   marked), H-3, H-4, and J-5.

KDOS words keep working because the inter-tile rule is still one rounding per
tile, but some expected values in their tests change.

### Phase 3 — Mode and state plumbing (complete)

Progress:

- **Format descriptors.** `shared/tile_formats.py` is the Python table used
  by the emulator and the hosted simulator. The native accelerator has
  `TILE_FORMATS` beside its EW codes, and the RTL tile engine decodes EW
  through `tile_format_is_float`, `tile_format_lane_log2`, and
  `tile_format_ready`. The 3-bit shortcuts (`& 0x7`, `mode_ew[2]`,
  `mode_ew[1:0]`, the FP16-or-BF16 branches) are gone, and the native
  accelerator's five copies of the TACC format check became one.
- **Widths.** `TMODE` keeps `[6:0]` and `TCTRL` keeps `[1:0]` on every write
  path: Python, native CSR writes, the hosted service, the RTL tile engine,
  and the cluster's per-caller shadows.
- **Fail closed.** Reserved EW 8–15, and EW 6 and 7 until Phases 4–5, trap
  every MEX tile operation before any memory, accumulator, or `TCTRL`
  effect. The RTL tile engine retires them with `MEX_FAULT_ILLEGAL` at
  admission. The TACC lifecycle keeps its own rule, and the spec now says
  so (§5.3).
- **TACC_STATUS.** Repacked as D2 in Python, native, the accelerator wrapper,
  and RTL. `format_ew` is 4 bits through `mp64_tacc.v`,
  `mp64_tacc_transfer.v`, `mp64_tile.v`, `mp64_cluster.v`, and `mp64_soc.v`.
- **Words.** `FP32-MODE` and `FP64-MODE` are in the BIOS (483 words) and are
  appended at the hosted core frontier (377 words).
- **Tests.** New emulator/native differential tests cover the write widths,
  the unready-format traps for raw and arithmetic operations, the status
  layout, and `CLEAR` in EW 6–9. The RTL tile and cluster benches check the
  widths and the admission trap, and `tb_tacc` checks `CLEAR` in EW 6, 7, 8,
  and 15. Each of these fails on the 3-bit decoders.
- **Regression gate.** The hosted simulator changed, so the canonical
  physical Desktop journey ran once, with Akashic `f2f06799` and this branch
  at `71ec1e8`. It passed in 251 s, with a peak aggregate RSS of 511 MB,
  clean trees, and the native simulator executor.

- **TMODE.** Implement the 4-bit `EW` in all four backends, with the D1
  reserved-format traps and the TMODE/TCTRL width rule.
- **Format descriptors.** Replace every "all FP is 16-bit" shortcut
  (`elem_bytes = 2`, `ew >= EW_FP16`, `mode_fp = mode_ew[2]`, the BF16
  `else` branches) with one format descriptor table per backend. Each entry
  holds lane bytes, lane count, accumulation format, canonical NaN, and
  whether the format is float.
- **TACC_STATUS.** Apply the D2 repack. Widen `format_ew` to 4 bits through
  `mp64_tacc.v`, `mp64_tacc_transfer.v`, `mp64_soc.v`, and `mp64_cluster.v`.
- **Fail closed.** EW 6 and 7 are now defined formats, but every operation in
  them traps until Phase 4 or 5 implements it. This keeps each backend fail
  closed in the meantime.
- **BIOS and hosted words.** Add `FP32-MODE` and `FP64-MODE` to the BIOS and
  to hosted `core_words.py`, and update the dictionary docs.

### Phase 4 — FP32/FP64 element-wise tile operations (complete)

Progress:

- **Admission rule.** `tile_formats.admits`, mirrored by `tile_op_admitted`
  in C++ and in `mp64_tile.v`, replaces Phase 3's blanket FP32/FP64 trap and
  encodes §5.2. The float-format decisions it makes:
  - PACK, UNPACK, VSHR, VSHL, and VCLZ are illegal in every float format.
    This changes FP16/BF16, where the three shifts used to run on 16-bit
    lanes.
  - FP64 WMUL is illegal.
  - The EXT.8 functions 4–7 wait for Phases 6 and 8.
  - FP32/FP64 reductions, DOT, and DOTACC wait for Phase 5, and FP32/FP64
    VSEL for Phase 6.
- **Software backends.** The FP32/FP64 element-wise operations and the raw
  lane operations run in the Python emulator, native accelerator, and hosted
  simulator, from `shared/ieee_fp.py`. Native FP64 FMA uses `std::fma`, and
  converting a double to FP64 now returns its bits directly (the old path
  shifted by −1 and dropped binary64 subnormals).
- **Timing.** The §10 table is `_FLOAT_EXTRA_CYCLES` in Python and
  `tile_float_extra_cycles` in C++. Tests pin the table's deltas in both CPUs
  and the RTL's four extra cycles (with `FMA_UNITS = 2`) against the
  zero-cost AND.
- **FMA unit.** `rtl/core/mp64_fma.v` pairs a 53-bit lane with a 24-bit lane.
  Each lane forms the exact product in a field of `max(2·SW + 3, 56)` bits
  and rounds once to binary32 or binary64. Details:
  - The 56-bit lower bound is what lets the 24-bit lane round correctly to
    binary64, which WMUL uses; the first vector run found this.
  - `tb_fma_unit` replays 1,055 generated vectors on both lanes, and a
    one-off sweep of 36,000 more random rows passed.
  - The lanes use separate multipliers. Sharing one partitioned multiplier
    array between them is an area refinement that would not change any
    result.
- **Tile engine.** `mp64_tile.v` has the `FMA_UNITS` parameter (1, 2, 4,
  or 8; production 2) and an `S_FMA` beat state. How it runs the arithmetic:
  - ADD is `a × 1 + b`, SUB is `a × 1 + (−b)`, MUL and WMUL are
    `a × b + (−0)`, and MAC and FMA take `[TDST]` as the addend.
  - MIN, MAX, ABS, AND, OR, and XOR are combinational over all lanes.
  - The immediate is converted exactly for every float format.
  - `tile_fp_vectors.vec` gains 262 FP32/FP64 rows, and all 1,264 rows
    pass.
- **Regression.** Passing: the full RTL list (tile, TACC, cluster, CPU,
  opcodes, multicore, TACC SoC, SoC smoke, SoC tile/icache, SoC
  elaboration), the Python/native suites, and the hosted suite (2,255).
  The hosted simulator changed, so the canonical physical Desktop journey
  ran once, with Akashic `f2f06799` and this branch at `1cb3bc5`. It passed
  in 202 s, with a peak aggregate RSS of 512 MB, clean trees, and the native
  simulator executor.

- **Element-wise operations.**
  - TALU ADD, SUB, MIN, MAX, ABS; AND, OR, and XOR are raw.
  - TMUL MUL, FMA, and MAC.
  - WMUL takes FP32 × FP32 to an exact binary64 product. FP64 WMUL traps.
- **Operands and lane shape.** Apply the broadcast and immediate rules of
  D17 and the lane-shape rules of D18.
- **RTL.**
  - Add the multi-format FMA unit, with its own bench and oracle vectors.
  - Add the `P` parameter.
  - Add a beat scheduler in `mp64_tile.v` modelled on the existing TAMAC
    beat logic (`tamac_beat_reg`, `mp64_tile.v:1733-1896`).
- **Timing.** Add the D8 cycle table to Python and C++.

### Phase 5 — FP32/FP64 reductions and TACC formats (complete)

Progress:

- **Software backends.** The Python reductions were already
  format-generic. The native ones (tree, publication, extremes, lane width)
  now take the accumulation format instead of assuming binary32. The
  admission rule refuses in FP32/FP64 only what §5.2 makes illegal and
  FP32/FP64 VSEL (then still Phase 6 work). TACC accepts FP32 (16 binary64 lanes, 128-byte
  image) and FP64 (8 lanes, 64-byte image), and the TAMAC arithmetic costs
  join the §10 table in both CPUs.
- **RTL tree.** `S_TREE` runs the canonical tree on the FMA units over
  binary64 values:
  - a product phase for DOT, DOTACC, and SUMSQ (WMUL-shaped for FP32,
    MUL-shaped for FP64);
  - exact widening for SUM and L1;
  - one group of `ceil(nodes / FMA_UNITS)` beats per level, written in
    place;
  - reserved `ACC_ACC` beats that also publish.

  MIN, MAX, MINIDX, and MAXIDX are combinational over the lanes widened to
  binary64. The extra cycles are exactly the §10 costs, and `tb_tile`
  checks each one.
- **RTL TACC.** Each FMA unit adds one exact product to one binary64
  accumulator lane per beat (8 beats for FP32, 4 for FP64). The transfer
  module derives the active beats and store mask from the format.
- **Vectors.** `tile_fp_vectors.vec` gains 240 FP32/FP64 reduction and dot
  rows under all four `TCTRL` states (1,504 rows). `tamac_fp_vectors.vec`
  gains six FP32/FP64 cases whose boundary values are hand-derived and
  checked against the emulator (12 cases). `tb_tacc_transfer` checks FP64
  staging.
- **Regression.** Passing:
  - the full RTL list;
  - the Python/native suites, including seeded native differentials for
    every FP32/FP64 reduction and TAMAC form;
  - the hosted suite (2,313);
  - the worker-spawning `test_tacc_contention.py` gate (1, 2, and 4
    workers).

  The hosted simulator changed, so the canonical physical Desktop journey
  ran once, with Akashic `f2f06799` and this branch at `565c9c4`. It passed
  in 203 s, with a peak aggregate RSS of 512 MB, clean trees, and the native
  simulator executor.

- **Reductions.** TRED SUM, SUMSQ, L1, MIN, MAX, MINIDX, and MAXIDX, and TMUL
  DOT and DOTACC, publishing binary64. Reductions use the canonical tree
  scheduled over the FMA units.
- **TACC formats.**
  - EW 6: 16 binary64 lanes. Each TAMAC adds the exact FP32 product with
    one rounding. Active image 128 bytes.
  - EW 7: 8 binary64 lanes. Each TAMAC is a true FMA. Active image 64
    bytes.
  - Both use the FMA units. The TACC transfer rule that only EW 0 and 1 use
    bytes 128-255 still holds.
- **Tests.** Extend the TACC vector generators and benches.

### Phase 6 — Conversions and compares (complete)

Progress:

- **Software backends.** `shared/tile_formats.admits` now takes the source
  selector and function byte and applies the §6 rules for VSEL, TCVT, and
  TCMP; TDIV and TSQRT trap until Phase 8. `shared/tile_float` gains
  `select`, `compare_mask`, and `convert_region`, built on the oracle. The
  Python emulator, native accelerator (its own exact integer/float
  conversions, checked by seeded differentials), and hosted simulator run all
  three. Float PACK and UNPACK trap everywhere.
- **Assembler.** `t.cvt FORMAT`, `t.cmp PRED[, Rn|inplace]`, `t.div`, and
  `t.sqrt` encode the EXT.8 functions.
- **Words.** The BIOS gains `TCVT ( ew -- )`, `TCMP ( pred -- )`, and
  `TVSEL ( -- )` (486 words); out-of-range arguments reach a trapping
  encoding. The hosted simulator binds the same three words (380).
- **RTL.** VSEL and TCMP are combinational in the compute cycle. TCVT has
  its own read, convert, write, and pad states: sixteen lane converters per
  beat, k tiles read or written in order, padded to exactly 4 + (k − 1)
  cycles. `tb_tile_ext` replays 536 emulator-generated rows
  (`tile_ext_vectors.vec`) covering VSEL and every TCMP predicate in all
  twelve modes and every legal TCVT pair under all four signedness and
  rounding settings.
- **KDOS `B.CVT` deferred.** A KDOS buffer-conversion word was planned, but
  `kdos.f` is pinned by whole-file blob tests and line-numbered fixtures, so
  any edit churns about fifty unrelated expectations. The BIOS `TCVT` word
  already converts any tile region. A KDOS wrapper belongs to the software
  consumers' own vertical (Phase 9 handoff note).
- **Regression.** The full RTL list and SoC elaboration, the Python and
  native suites, the BIOS system tests, and the hosted suite pass. The
  hosted simulator changed, so the physical Desktop journey ran once, with
  Akashic `f2f06799` and this branch at `9adbd94`. It passed in 232 s, with
  a peak aggregate RSS of 512 MB and the native simulator executor.

### Phase 7 — Scalar FP unit (complete)

Progress:

- **One definition.** `shared/scalar_fp.py` defines the engine: decoding
  rules, reserved encodings, which operations use `FPCSR.RM`, the §10
  costs, every result and flag (from the exact oracle), and the §11 BIOS
  word table. The spec now fixes two details Phase 1 left open: operations
  `0x00`–`0x04`, `0x07`, `0x08`, `0x38`–`0x3B`, and `0x3D` use `FPCSR.RM`,
  decided by `op[5:0]` alone; and FDIV/FSQRT cost 15 extra cycles on S and
  30 on D.
- **Python emulator.** Executes `FC` and REX+`FC`, keeps `FPCSR` (CSR
  `0x0D`), traps F7 and FD–FF at the prefix byte, and sizes `FC` for SKIP.
  Microcores keep a private `FPCSR`, pay the +3-cycle cluster cost, and trap
  when standalone.
- **Native accelerator.** `FPCSR` is native state (CSR access, sync,
  checkpoint). The shared decoder treats `FC` as an extension engine and
  F7/FD–FF as an illegal prefix; each `FC` instruction is rewound and run
  by the Python oracle. This keeps one exact implementation; a native
  arithmetic path is a later speed-up if software starts to depend on it.
  The DBT needs no change, because it lowers only ordinary decoded
  operations and leaves engines to the interpreter.
- **Tools and words.** The assembler and disassembler know the `FC`
  mnemonics. The BIOS gains the 52 §11 words (538 words), and the hosted
  simulator binds the same 52 to `shared/scalar_fp` (432 words).
- **RTL.**
  - `mp64_fp_round.v` rounds an exact magnitude once to binary16, bfloat16,
    binary32, or binary64 in any mode, with OF, UF (tininess after
    rounding), and NX. The FMA core now rounds through it, with a mode input
    and flags output; the tile lanes pass RNE, and all FMA vectors still
    pass.
  - `mp64_fpu.v` is the scalar unit: add, subtract, multiply, FMA, and FMS
    on one FMA lane; conversions, FRND, and divide/square-root results
    through the rounder; and a restoring divide and square-root recurrence
    at two bits per cycle. Its latency is always the §10 cost.
  - Each full core owns one unit. Each cluster shares one unit through a
    round-robin arbiter with its own request port; each microcore keeps its
    own `FPCSR` and sends its RM with the request.
  - Both cores decode `FC`, grow to four bytes for FMA/FMS, trap reserved
    encodings and F7/FD–FF, SKIP over `FC`, and set FLAGS for FCMP.
- **Vectors and benches.**
  - `tb_fpu` replays 3,200 rows from `shared/scalar_fp` over all 78 legal
    operations in both formats and every mode, checking results, flags,
    FCMP bits, and exact latency.
  - `tb_cpu_fp` runs a generated full-core program through fetch, decode,
    FPU, writeback, SKIP, and three trap kinds with RTI, and compares
    registers, `FPCSR`, FLAGS, and 396 stored results with the Python
    emulator.
  - `tb_cluster` runs `FC` on four contending microcores with private
    rounding modes and checks each against the Python microcores.
- **Found on the way.** The RTL gives REX+LDI the ten-byte EXT.IMM64 length
  (§7). A KDOS APP-LOAD test that already failed on `main` now loops instead
  of failing, because its wild code reaches the new prefix traps (§7).

### Phase 8 — Tile divide and square root (complete)

Progress:

- **Definition.** `shared/tile_formats` admits TDIV in float formats with
  SS=0, 1, or 3 and TSQRT with SS=0 only, both with function-byte bits
  `[7:3]` clear. `shared/tile_float` computes the lanes with the oracle's
  `div` and `sqrt`. TSQRT reads only `[TSRC0]` in every backend.
- **Cost.** `TDIV` and `TSQRT` cost 144 extra cycles in FP16 and BF16 and
  120 in FP32 and FP64 (§10): two units take the lanes in pairs, each pair
  one start cycle, the recurrence (14, 26, or 56 bits at two per cycle),
  and one capture cycle.
- **Software.** The Python emulator and hosted simulator use the oracle.
  The native accelerator divides and takes square roots in binary64 and
  rounds once to the lane format, which is exact because 53 ≥ 2p + 2 for
  every lane format; seeded differentials hold it to the emulator. The
  BIOS gains `TDIV` and `TSQRT` (540 words) and the hosted simulator binds
  them at the frontier (434 words).
- **RTL.** The tile engine instantiates `FMA_UNITS` copies of
  `mp64_fp_divsqrt.v`, the unit the scalar FPU uses, and sequences lane
  groups in a new `S_DIV` state. `tb_tile_ext` replays 64 new
  emulator-generated TDIV and TSQRT rows in every float format and source
  form and checks the exact extra cycles.
- **Cleanup.** The native admission table no longer allows FP16/BF16 PACK
  and UNPACK; it now mirrors `shared/tile_formats.admits` exactly.

### Phase 9 — Closure (complete)

- **Parity sweep.** `make float-parity` runs, one step at a time, every
  check that holds a backend to the exact oracle: the oracle's vectors, the
  scalar engine and the native accelerator's seeded differentials against
  the Python emulator, the hosted words against the emulator, and the RTL
  replaying the emulator-generated vectors after regenerating each file
  byte for byte (`fp_exact`, `fma_unit`, `fpu`, `tile_fp`, `tile_ext`,
  `cpu_fp`, `tacc_cycles`). It passes: 1,217 Python and native tests,
  297 hosted tests, and every RTL vector set.
- **Regression.** `test_system.py` passes in fresh-process chunks except
  the three THROW-during-load tests recorded in §7, which fail the same way
  before this work. The hosted suite (2,472), the full RTL list, and SoC
  elaboration pass. The hosted simulator changed in Phases 7 and 8, so the
  physical Desktop journey ran once, with Akashic `f2f06799` and this
  branch at `c5cb5b8`. It passed in 164 s, with a peak aggregate RSS of
  512 MB, clean trees, and the native simulator executor.
- **Docs.** The README carries a manual resource estimate that includes the
  float datapath and says the chip no longer fits the Kintex-7 325T whole;
  the ROADMAP lists the work; the non-determinism audit's cluster
  arbitration item now covers the shared FP unit.
- **Akashic handoff.** These belong to Akashic's own vertical; nothing here
  changes that repository.
  - `akashic/math/fp32.f` does binary32 arithmetic in software. The `F32`
    BIOS words (`F32+`, `F32*`, `F32/`, `F32SQRT`, `S>F32`, `F32>S`, ...)
    now do the same operations correctly rounded in one instruction each.
  - `akashic/math/fp16.f:189` adds the binary32 bit patterns TDOT leaves in
    ACC0 with an integer `+`. That is wrong for every nonzero sum; `F32+`
    or `TCTRL` ACC_ACC accumulation gives the correct binary32 sum.
  - `akashic/math/simd.f` has mode words and tables for U8–I64 and FP16
    only; it needs FP32 and FP64 (`FP32-MODE`, `FP64-MODE`, TMODE 6 and 7)
    and can use `TCVT`, `TCMP`, `TVSEL`, `TDIV`, and `TSQRT`.
  - The planned KDOS `B.CVT` buffer-conversion word was deferred in Phase 6;
    `TCVT` covers the need.
- **Instruction fault handlers.** Phases 7 and 8 made reserved encodings,
  reserved rounding modes, and F7/FD–FF trap, and the BIOS left the
  illegal-op, alignment, and divide-by-zero IVT slots empty, so each of
  those faults jumped to address 0 and silently restarted the machine. The
  BIOS now reports each one (fault, address, PC, core) and recovers: core 0
  returns to the prompt with clean stacks, and a worker core ends its job
  and idles. Before reporting, the BIOS calls a `FAULT-XT!` callback with a
  standard throw code (-21 illegal instruction, -23 alignment, -10 divide by
  zero). KDOS installs `_KDOS-FAULT`, which throws the code to the innermost
  `CATCH` of the faulting task or worker core, so a fault inside `CATCH` or a
  checked load unwinds like any exception and leaves the handler chain
  intact; with no `CATCH` it returns and the BIOS reports. The hosted
  simulator routes its divide-by-zero and illegal-instruction traps the
  same way.

## 6. Testing and resource rules

- **Entry points.** Use `make test-sequential TEST_PATH=… K=…`,
  `make test-simulator`, `make test-quick`, and the RTL leaf targets
  `make -C rtl/sim fp_exact|tile|tacc|tacc_cycles`. Direct `pytest` is
  blocked without `MP64_VIA_MAKE=1`.
- **Lightweight, run freely.** The oracle tests, `test_fp_formats.py`,
  `test_tacc_isa.py`, `test_native_mex_oracle.py`, the hosted simulator tile
  tests, and the RTL leaf benches.
- **Heavyweight, one at a time.** These run within the existing watchdog and
  RSS guards:
  - `test_system.py::TestKDOSFP16` and the BIOS TACC tests;
  - the RTL `cluster`, `tacc_soc`, `soc_smoke`, and `soc_elaborate` targets;
  - the physical Desktop journey.
- **Ask first.** Ask before running `test_tacc_contention.py`, which spawns
  workers, or any synthesis run.
- **While iterating, run narrow selectors only.** The Desktop journey is a
  final regression, never an iteration tool.

## 7. Defects found during the survey, not on this critical path

These are recorded here and left alone unless a phase cannot be correct
without fixing them.

- **RTL instruction length.** Fixed on 2026-12-11 with release plan Part 3e.
  `instr_len` used a generic `has_ext` flag, so a REX prefix in front of IMM
  was given the 10-byte EXT.IMM64 length (`rtl/pkg/mp64_cpu_funcs.vh`), and
  `ldi r16, 0` made the full core skip the following bytes. It now takes the
  modifier itself, and `tb_cpu_fp` clears R16-R31 with REX LDI.
- **Unknown crypto units.** Full-core RTL runs EXT.CRYPTO units 3-F as a NOP,
  while Python and the microcores trap (`mp64_cpu.v:1745-1748`).
- **Divide timing.** Emulator DIV costs 4 cycles, while RTL takes about 65.
- **Docs out of step with code.**
  - Docs list WMUL/MAC/FMA at +1 cycle; the code charges +2.
  - `docs/tile-engine.md:502-505` says RTL does not implement TACC, which
    contradicts `docs/isa-reference.md`.
- **Unaligned tile addresses.** The backends still disagree on them
  (`docs/tile-engine.md:72-78`).
- **Unused `S` flag.** The FLAGS `S` bit is documented as sticky saturation
  but nothing sets it.
- **Unmasked CSRs in C++.** Native C++ does not mask SB, SR, SC, or SW on
  write.
- **Integer immediate splat.** Every backend copies the immediate into every
  byte, so a 16-bit lane receives `0x0505` for immediate 5. The docs say it
  adds a small constant to every element. Float formats get their own exact
  rule (D17).
- **Non-asserting emulator tests.** `tests/test_megapad64.py` reports every
  check through a `check()` helper that never fails the test. Only
  `test_tile_fp` now asserts.
- **Unassigned extended functions.** Fixed in Phase 6: functions 6 and 7
  are TCVT and TCMP, and 4 and 5 trap in every backend until Phase 8.
- **Generated BIOS images.** The checked-in `bios.rom` and `fpga/bios.hex`
  were already out of step with `bios.asm` before this branch, and nothing at
  runtime reads them except the FPGA ROM image. Regenerate them in their own
  commit, as `1672dd4` did.
- **RTL integer accumulator width.** RTL integer reductions write only ACC0
  when neither `ACC_ZERO` nor `ACC_ACC` is set, and add only within ACC0
  under `ACC_ACC`. Python keeps a 256-bit sum across ACC0–ACC3. The golden
  vectors therefore run integer reductions and raw POPCNT with `ACC_ZERO`.
- **RTL FP16/BF16 timing.** The RTL computes FP16/BF16 MUL, MAC, FMA, WMUL,
  DOT, and DOTACC in the single compute cycle, while the §10 model (and the
  emulator) charges 1, 2, 2, 2, 3, and 3 extra cycles. FP32/FP64 match the
  model.
- **KDOS loads after a THROW.** Resolved since: the loader
  restores its own state, and three tests failed for other reasons.
  - `TestAppLoad::test_app_load_throw_restores_loader_and_machine_state`
    and
    `TestKDOSModuleSystem::test_relative_require_throw_rolls_back_and_retries`
    caught the THROW across a plain `EVALUATE` and left the BIOS evaluator
    one level deep with a failure recorded. The BIOS then ran no later
    `EVALUATE`, so the repeated load evaluated nothing and rethrew the old
    code at the prompt, where it was uncaught. KDOS now shadows `EVALUATE`
    with a word that returns the evaluator to its depth when an exception
    passes, as `EVALUATE-CHECKED` does, and the tests catch as ordinary
    code would.
  - `TestKDOSDynamicModuleRegistry::test_nested_throw_rolls_back_all_provisional_ids_then_retries`
    expected a finished nested dependency to survive its parent's failure.
    The loader rolls it back with the parent, as KDOS.md says, and the test
    now expects that.
- **Uncaught KDOS `THROW`.** Fixed since: with no `CATCH` frame, `THROW`
  prints `uncaught THROW` and its code and takes the BIOS `ABORT`
  (`: T5 5 THROW ; T5` returns to the prompt). It ran `0 RP!` into wild
  code before.
- **`ABORT` inside KDOS `CATCH`.** Fixed since: BIOS `QUIT`, where `ABORT`
  and `ABORT"` end, runs a callback installed with `QUIT-XT!`, and KDOS's
  clears the chain head of the context whose stack was reset. The head
  kept naming the dead frame before, and a later `THROW` or instruction
  fault unwound into it.
- **`test_system.py` memory in one process.** Run as one pytest process,
  the file's memory grows past the 3.5 GiB guard around the network-stack
  tests, although each test alone stays under 500 MiB. Run it in chunks of
  a few hundred tests, each in a fresh process under the RSS guard.
- **Stale benchmark pin on `main`.**
  `tests/test_native_cycle_execution.py::test_phase0_oracle_captures_bus_state_and_requires_quiescence`
  expects `bench_phase0_concurrency.SCHEMA_VERSION == 20`; the script is at
  26. This belongs to the simulator speed work on `main`.
