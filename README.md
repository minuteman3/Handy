Handy
=====

My final undergraduate project: Handy, a virtual ARM7TDMI in Haskell.

Building & running
==================

Requires GHC and `cabal` (tested with GHC 9.14.1 / cabal 3.16).

```bash
    cabal build all          # build the library and the Handy executable
    cabal run Handy -- PROG  # run a raw big-endian ARM binary image named PROG
    cabal repl               # explore interactively (Main exports demo/test programs)
```

Testing
=======

```bash
    cabal test
```

The test suite (`test/Spec.hs`) is an executable record of the code review in
[`REVIEW.md`](REVIEW.md). Every critical/high/medium defect that review documented
and that is expressible as a unit test has now been **fixed**, and each carries a
passing regression test keyed to its finding ID (`C1`, `H3`, …) — so the test turns
red if the defect is ever reintroduced. The fixes live in two groups: "Fixed
defects" (the first pass: C1–C5, H3–H16) and "Additional findings — now fixed"
(the second pass: H1, H2, H12, H15, M1–M3, M7, M8, M10–M13, M17, L3, S7, S8). The
design/representation and scope-boundary findings (e.g. big-endian memory, unaligned
reads, unimplemented SWI/MSR/LDRH) are pinned as passing *characterisation* tests of
current behaviour. A handful of findings (space leaks, perf, `app/Main.hs`-only code,
and features needing a reference implementation) are noted in `REVIEW.md` but are not
expressible as unit tests.
