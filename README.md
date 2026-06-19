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

The test suite (`test/Spec.hs`) is also an executable record of known defects: see
[`REVIEW.md`](REVIEW.md) for the full code review. Known bugs are encoded as
*expected failures*, so a green run means every documented bug is still present
exactly as described — and a fixed bug turns its test red until it is reclassified.
