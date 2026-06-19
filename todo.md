#TODO

Implementation status (see [REVIEW.md](REVIEW.md) for correctness caveats — several
of these are implemented but contain bugs):

- [x] Memory architecture and loads/stores  *(implemented; LDM/STM has bugs — see C5/H14)*
- [x] CPSR overflow and carry flags  *(implemented; C/V wrong for several cases — see C1/C3/H1/H16)*
- [x] S flag on instructions  *(implemented via `getS`, but non-exhaustive — see C4)*
- [x] Bitwise operation instructions
- [x] Fix RRX  *(implemented; still corrupts bit 30 — see H5)*

The authoritative list of outstanding correctness work is now [REVIEW.md](REVIEW.md).
