{-# LANGUAGE GADTs, ScopedTypeVariables #-}

-- | Executable specification for the Handy ARM7TDMI emulator.
--
-- Two kinds of test live here:
--
--   * "Correct behaviour" — assertions for the parts that are right
--     (they pass on the current code).
--
--   * "Known bugs" — each asserts the *correct* ARM7TDMI behaviour and is
--     wrapped in 'expectFailBecause', tagged with the finding ID from
--     REVIEW.md (C1, H3, ...). A known-bug test is GREEN while the bug is
--     present and turns RED the moment the bug is fixed, forcing whoever
--     fixes it to reclassify the test. So this file can never silently
--     drift out of sync with the code.
--
-- Run with:  cabal test   (or: cabal run handy-tests)

module Main (main) where

import Prelude hiding (EQ, LT, GT)

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty, (===))
import Test.Tasty.ExpectedFailure (expectFailBecause)

import Data.Int  (Int32)
import Data.Word (Word8, Word32)
import qualified Data.ByteString.Lazy as BL
import Control.Monad.State (execStateT)

import Handy.Instructions
import Handy.Registers
import Handy.StatusRegister
import Handy.ALU
import Handy.Util         (isCarry, isOverflow, chunkWord32)
import Handy.Memory
import Handy.Encoder      (serialiseInstruction)
import Handy.Decoder      (decode)
import Handy.CPU          (Machine(..), execute', run)

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

mkRF :: [(Register, Int32)] -> RegisterFile
mkRF = foldr (\(r, v) f -> set f r v) blankRegisterFile

mkMachine :: [(Register, Int32)] -> Memory -> Machine
mkMachine regs mem = Machine
  { registers   = mkRF regs
  , memory      = mem
  , cpsr        = blankStatusRegister
  , fetchR      = Nothing
  , decodeR     = Nothing
  , executeR    = Nothing
  , stall       = 0
  , executing   = True
  , totalCycles = 0
  }

-- | Encode an instruction to a 32-bit word, then decode it back.
roundTrip :: Instruction -> Maybe Instruction
roundTrip i = decode (Just (BL.pack (chunkWord32 (serialiseInstruction i))))

-- | Load a program into memory exactly as Main does (big-endian words at 0,4,..).
loadProgram :: [Instruction] -> Memory
loadProgram is =
  foldr (\(a, w) m -> writeWord m a w) blankMemory
        (zip ([0,4..] :: [Word32]) (map serialiseInstruction is))

-- Field extractors that avoid forcing 'show' (which is partial — H15).
isUMULL :: Maybe Instruction -> Bool
isUMULL (Just UMULL{}) = True
isUMULL _              = False

ldmAddr :: Maybe Instruction -> Maybe AddressingModeMulti
ldmAddr (Just (LDM _ a _ _ _)) = Just a
ldmAddr _                      = Nothing

main :: IO ()
main = defaultMain (testGroup "Handy" [correct, knownBugs])

--------------------------------------------------------------------------------
-- Correct behaviour (expected to pass)
--------------------------------------------------------------------------------

correct :: TestTree
correct = testGroup "Correct behaviour"
  [ testGroup "ALU arithmetic / logical"
    [ testCase "ADD R0 = R1 + R2" $
        get (fst (compute (ADD AL S R0 (ArgR R1) (ArgR R2) NoShift)
                          (mkRF [(R1,10),(R2,20)]) blankStatusRegister)) R0 @?= 30
    , testCase "SUB R0 = R1 - R2" $
        get (fst (compute (SUB AL S R0 (ArgR R1) (ArgR R2) NoShift)
                          (mkRF [(R1,20),(R2,5)]) blankStatusRegister)) R0 @?= 15
    , testCase "MOV immediate" $
        get (fst (compute (MOV AL NoS R0 (ArgC 42) NoShift)
                          blankRegisterFile blankStatusRegister)) R0 @?= 42
    , testCase "AND masks low nibble" $
        get (fst (compute (AND AL NoS R0 (ArgR R1) (ArgC 0x0F) NoShift)
                          (mkRF [(R1,0xFF)]) blankStatusRegister)) R0 @?= 0x0F
    , testCase "CMP writes no destination (uses None)" $
        get (fst (compute (CMP AL (ArgR R1) (ArgR R2) NoShift)
                          (mkRF [(R1,5),(R2,5),(R0,99)]) blankStatusRegister)) R0 @?= 99
    , testCase "ADD sets Z when result is zero" $
        zero (snd (compute (SUB AL S R0 (ArgR R1) (ArgR R2) NoShift)
                           (mkRF [(R1,7),(R2,7)]) blankStatusRegister)) @?= True
    ]

  , testGroup "Barrel shifter"
    [ testCase "LSL #4 value" $
        fst (computeShift (ArgC 1) (LSL (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 16
    , testCase "LSL #1 carry-out from bit 31" $
        carry (snd (computeShift (ArgC minBound) (LSL (ArgC 1)) blankRegisterFile blankStatusRegister)) @?= True
    , testCase "ROR #4 of 0x1" $
        fst (computeShift (ArgC 1) (ROR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10000000
    ]

  , testGroup "Condition codes (checkCondition)"
    [ testCase "EQ when Z set"            $ checkCondition EQ (blankStatusRegister {zero=True})                       @?= True
    , testCase "NE false when Z set"      $ checkCondition NE (blankStatusRegister {zero=True})                       @?= False
    , testCase "GE when N==V"             $ checkCondition GE (blankStatusRegister {negative=True, overflow=True})    @?= True
    , testCase "LT when N/=V"             $ checkCondition LT (blankStatusRegister {negative=True, overflow=False})   @?= True
    , testCase "GT when !Z && N==V"       $ checkCondition GT (blankStatusRegister {negative=True, overflow=True})    @?= True
    , testCase "HI when C && !Z"          $ checkCondition HI (blankStatusRegister {carry=True, zero=False})          @?= True
    , testCase "LS when !C"               $ checkCondition LS (blankStatusRegister {carry=False})                     @?= True
    ]

  , testGroup "Multiply"
    [ testCase "MUL R0 = R1 * R2" $
        get (fst (compute (MUL AL NoS R0 (ArgR R1) (ArgR R2))
                          (mkRF [(R1,6),(R2,7)]) blankStatusRegister)) R0 @?= 42
    , testCase "SMULL: (-2^31) * 2 = -2^32 (lo=0, hi=-1)" $ do
        let (rf',_) = compute (SMULL AL NoS R2 R3 (ArgR R0) (ArgR R1))
                              (mkRF [(R0, minBound), (R1, 2)]) blankStatusRegister
        get rf' R2 @?= 0
        get rf' R3 @?= (-1)
    ]

  , testGroup "Util flag helpers (non-negative operands)"
    [ testCase "isOverflow 0x7FFFFFFF + 1 = True"  $ isOverflow maxBound 1 @?= True
    , testCase "isOverflow 1 + 1 = False"          $ isOverflow 1 1        @?= False
    , testCase "isCarry (+) 1 1 = False"           $ isCarry (+) 1 1       @?= False
    ]

  , testGroup "Memory (big-endian, internally consistent)"
    [ testCase "word round-trip" $
        getWord (writeWord blankMemory 0 0xDEADBEEF) 0 @?= 0xDEADBEEF
    , testProperty "writeWord/getWord round-trip" $
        \(w :: Word32) -> getWord (writeWord blankMemory 0 w) 0 === w
    , testProperty "writeByte/getByte round-trip" $
        \(a :: Word32) (b :: Word8) -> getByte (writeByte blankMemory a b) a === b
    ]

  , testGroup "Encoder/Decoder round-trip (forms that work)"
    [ testCase "MOV immediate round-trips" $
        (roundTrip (MOV AL NoS R0 (ArgC 42) NoShift) == Just (MOV AL NoS R0 (ArgC 42) NoShift)) @?= True
    , testCase "B round-trips" $
        (roundTrip (B AL (ArgC 4)) == Just (B AL (ArgC 4))) @?= True
    ]

  , testGroup "CPU / pipeline"
    [ testCase "R15 reads as instruction+8 (pipeline offset)" $ do
        let prog = [MOV AL NoS R1 (ArgR R15) NoShift, HALT]
        final <- execStateT run (mkMachine [] (loadProgram prog))
        get (registers final) R1 @?= 8
    ]
  ]

--------------------------------------------------------------------------------
-- Known bugs (asserted as CORRECT behaviour, expected to fail until fixed)
--------------------------------------------------------------------------------

knownBugs :: TestTree
knownBugs = testGroup "Known bugs (expected failures)"
  [ -- C1
    expectFailBecause "C1: computeSbc adds instead of subtracting (ALU.hs:141)" $
      testCase "SBC 10 - 3 with C=1 should be 7" $
        computeSbc (blankStatusRegister {carry=True}) (10 :: Int32) 3 @?= 7

    -- C2
  , expectFailBecause "C2: immediate LSR does a LEFT shift (ALU.hs:345)" $
      testCase "LSR #4 of 0x100 should be 0x10" $
        fst (computeShift (ArgC 0x100) (LSR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10
  , expectFailBecause "C2: immediate ASR does a LEFT shift (ALU.hs:345)" $
      testCase "ASR #4 of 0x100 should be 0x10" $
        fst (computeShift (ArgC 0x100) (ASR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10

    -- C3
  , expectFailBecause "C3: isCarry sign-extends negative operands (Util.hs:13)" $
      testCase "isCarry (+) (-1) 1 should be True (0xFFFFFFFF + 1 carries)" $
        isCarry (+) (-1) 1 @?= True

    -- C4
  , expectFailBecause "C4: getS is non-exhaustive — crashes on ADC (Instructions.hs:130)" $
      testCase "getS (ADC ...) should be NoS" $
        getS (ADC AL NoS R0 (ArgR R1) (ArgR R2) NoShift) @?= NoS
  , expectFailBecause "C4: getS is non-exhaustive — crashes on BIC (Instructions.hs:130)" $
      testCase "getS (BIC ...) should be NoS" $
        getS (BIC AL NoS R0 (ArgR R1) (ArgR R2) NoShift) @?= NoS

    -- C5
  , expectFailBecause "C5: LDM/STM hardcode a 3-element range (CPU.hs:166)" $
      testCase "STM IA of 4 regs writes the 3rd register to base+8" $ do
        let m0 = mkMachine [(R0,100),(R1,11),(R2,22),(R3,33),(R4,44)] blankMemory
        m1 <- execStateT (execute' (STM AL IA (ArgR R0) NoUpdate [R1,R2,R3,R4])) m0
        getWord (memory m1) 108 @?= 33

    -- H3
  , expectFailBecause "H3: TST/TEQ discard the barrel-shifter carry-out (ALU.hs:102)" $
      testCase "TST R1, R2, LSL #1 should set C from the shifter" $
        carry (snd (compute (TST AL (ArgR R1) (ArgR R2) (LSL (ArgC 1)))
                            (mkRF [(R1,0xFF),(R2,minBound)]) blankStatusRegister)) @?= True

    -- H4
  , expectFailBecause "H4: ASR #0 (= ASR #32) returns 0 instead of sign-extension (ALU.hs:344)" $
      testCase "ASR #0 of -1 should be -1 (all sign bits)" $
        fst (computeShift (ArgC (-1)) (ASR (ArgC 0)) blankRegisterFile blankStatusRegister) @?= (-1)

    -- H5
  , expectFailBecause "H5: RRX arithmetic-shifts a signed Int32, corrupting bit 30 (ALU.hs:365)" $
      testCase "RRX of 0xFFFFFFFE with C=0 should be 0x7FFFFFFF" $
        fst (computeShift (ArgC (-2)) RRX blankRegisterFile blankStatusRegister) @?= 0x7FFFFFFF

    -- H6
  , expectFailBecause "H6: ROR by a register multiple of 32 hits a non-exhaustive guard (ALU.hs:376)" $
      testCase "ROR by register value 32 should leave the value unchanged" $
        fst (computeShift (ArgR R1) (ROR (ArgR R2)) (mkRF [(R1,0x1234),(R2,32)]) blankStatusRegister) @?= 0x1234

    -- H7
  , expectFailBecause "H7: checkCondition is missing the NV case (ALU.hs:400)" $
      testCase "checkCondition NV should be False" $
        checkCondition NV blankStatusRegister @?= False

    -- H8
  , expectFailBecause "H8: SMLAL accumulate sign-extends the low word into the high word (ALU.hs:221)" $
      testCase "SMLAL 1*1 + 0x80000000 should leave hi-word = 0" $ do
        let (rf',_) = compute (SMLAL AL NoS R2 R3 (ArgR R0) (ArgR R1))
                              (mkRF [(R0,1),(R1,1),(R2,minBound),(R3,0)]) blankStatusRegister
        get rf' R3 @?= 0

    -- H9
  , expectFailBecause "H9: BX discards the & 0xFFFFFFFE address mask (CPU.hs:122)" $
      testCase "BX to 0x1001 should mask bit 0 (PC = 0x1000 - 4)" $ do
        m1 <- execStateT (execute' (BX AL (ArgR R1))) (mkMachine [(R1,0x1001)] blankMemory)
        get (registers m1) PC @?= 0xFFC

    -- H10
  , expectFailBecause "H10: UMULL is never decoded (Decoder.hs:77)" $
      testCase "encode then decode UMULL should yield a UMULL" $
        isUMULL (roundTrip (UMULL AL NoS R0 R1 (ArgR R2) (ArgR R3))) @?= True

    -- H11
  , expectFailBecause "H11: register-shifted SUB with S=0 fails to decode (Decoder.hs:310)" $
      testCase "SUB (reg-shift, S=0) should round-trip" $
        let i = SUB AL NoS R0 (ArgR R1) (ArgR R2) (LSL (ArgR R3))
        in (roundTrip i == Just i) @?= True

    -- H13
  , expectFailBecause "H13: register-offset LDR omits the I-bit, decoding as immediate (Encoder.hs:96)" $
      testCase "register-offset LDR should round-trip" $
        let i = LDR AL (ArgR R0) (RegPreIndex (ArgR R1) (ArgR R2) (LSL (ArgC 0)) NoUpdate Up)
        in (roundTrip i == Just i) @?= True

    -- H14
  , expectFailBecause "H14: LDMEA encodes L-agnostically; LDMEA should mean DB (Encoder.hs:114)" $
      testCase "LDMEA should decode to a decreasing-before mode" $
        ldmAddr (roundTrip (LDM AL EA (ArgR R0) NoUpdate [R1,R2,R3])) @?= Just DB

    -- H16
  , expectFailBecause "H16: SUB overflow uses negate b, wrong for b = INT_MIN (Util.hs:19)" $
      testCase "0 - INT_MIN should set the V (overflow) flag" $
        overflow (snd (compute (SUB AL S R0 (ArgR R1) (ArgC minBound) NoShift)
                              (mkRF [(R1,0)]) blankStatusRegister)) @?= True
  ]
