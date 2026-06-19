#TODO

Implementation status (see [REVIEW.md](REVIEW.md) for correctness caveats — several
of these are implemented but contain bugs):

- [x] Memory architecture and loads/stores  *(LDM/STM range C5, stack-alias H14/L3, register-order S7 and R15-store S8 now fixed)*
- [x] CPSR overflow and carry flags  *(C1/C3/H16 and H1 — ADC/SBC/RSC carry-in flags — now fixed)*
- [x] S flag on instructions  *(implemented via `getS`; C4 non-exhaustiveness fixed for ALU instructions)*
- [x] Bitwise operation instructions
- [x] Fix RRX  *(H5 bit-30 corruption now fixed)*

The authoritative list of outstanding correctness work is now [REVIEW.md](REVIEW.md).
