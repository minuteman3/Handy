{-# LANGUAGE GADTs, ScopedTypeVariables #-}

-- | Executable specification for the Handy ARM7TDMI emulator.
--
-- Tests are grouped by SUBSYSTEM (ALU, barrel shifter, condition codes,
-- multiply, memory, encode/decode, CPU/pipeline, block transfer, …) rather than
-- by when they were written. A test name beginning with a finding ID (C1, H3,
-- M1, S7, …) is a regression test for that REVIEW.md finding: the defect has
-- been fixed, so the test turns RED if it is ever reintroduced. Names without an
-- ID assert behaviour that was always correct.
--
-- Run with:  cabal test   (or: cabal run handy-tests)

module Main (main) where

import Prelude hiding (EQ, LT, GT)

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty, (===))

import Data.Int  (Int32)
import Data.Word (Word8, Word32)
import qualified Data.ByteString.Lazy as BL
import Control.Monad.State (execStateT)
import Control.Exception (try, evaluate, SomeException)

import Handy.Instructions
import Handy.Registers
import Handy.StatusRegister
import Handy.ALU
import Handy.Util         (isCarry, isOverflow, chunkWord32, bitmask)
import Handy.Memory
import Handy.Encoder      (serialiseInstruction)
import Handy.Decoder      (decode)
import Handy.CPU          (Machine(..), execute', run, incPC)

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
main = defaultMain $ testGroup "Handy"
  [ aluDataProc
  , barrelShifter
  , conditionCodes
  , multiplyGroup
  , utilHelpers
  , memoryGroup
  , representation
  , encodeDecode
  , decoderScope
  , cpuPipeline
  , blockTransfer
  ]

--------------------------------------------------------------------------------
-- ALU — data processing & status flags
--------------------------------------------------------------------------------

aluDataProc :: TestTree
aluDataProc = testGroup "ALU — data processing & flags"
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

  , testCase "C1: SBC 10 - 3 with C=1 should be 7" $
      computeSbc (blankStatusRegister {carry=True}) (10 :: Int32) 3 @?= 7

  , testCase "H1: ADCS 0xFFFFFFFF + 0 with carry-in should set C" $
      carry (snd (compute (ADC AL S R0 (ArgR R1) (ArgR R2) NoShift)
                          (mkRF [(R1,-1),(R2,0)]) (blankStatusRegister {carry=True}))) @?= True

  , testCase "H3: TST R1, R2, LSL #1 should set C from the shifter" $
      carry (snd (compute (TST AL (ArgR R1) (ArgR R2) (LSL (ArgC 1)))
                          (mkRF [(R1,0xFF),(R2,minBound)]) blankStatusRegister)) @?= True

  , testCase "H16: 0 - INT_MIN should set the V (overflow) flag" $
      overflow (snd (compute (SUB AL S R0 (ArgR R1) (ArgC minBound) NoShift)
                            (mkRF [(R1,0)]) blankStatusRegister)) @?= True
  ]

--------------------------------------------------------------------------------
-- ALU — barrel shifter
--------------------------------------------------------------------------------

barrelShifter :: TestTree
barrelShifter = testGroup "ALU — barrel shifter"
  [ testCase "LSL #4 value" $
      fst (computeShift (ArgC 1) (LSL (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 16
  , testCase "LSL #1 carry-out from bit 31" $
      carry (snd (computeShift (ArgC minBound) (LSL (ArgC 1)) blankRegisterFile blankStatusRegister)) @?= True
  , testCase "ROR #4 of 0x1" $
      fst (computeShift (ArgC 1) (ROR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10000000

  , testCase "C2: LSR #4 of 0x100 should be 0x10" $
      fst (computeShift (ArgC 0x100) (LSR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10
  , testCase "C2: ASR #4 of 0x100 should be 0x10" $
      fst (computeShift (ArgC 0x100) (ASR (ArgC 4)) blankRegisterFile blankStatusRegister) @?= 0x10

  , testCase "H4: ASR #0 of -1 should be -1 (all sign bits)" $
      fst (computeShift (ArgC (-1)) (ASR (ArgC 0)) blankRegisterFile blankStatusRegister) @?= (-1)

  , testCase "H5: RRX of 0xFFFFFFFE with C=0 should be 0x7FFFFFFF" $
      fst (computeShift (ArgC (-2)) RRX blankRegisterFile blankStatusRegister) @?= 0x7FFFFFFF

  , testCase "H6: ROR by register value 32 should leave the value unchanged" $
      fst (computeShift (ArgR R1) (ROR (ArgR R2)) (mkRF [(R1,0x1234),(R2,32)]) blankStatusRegister) @?= 0x1234

  , testCase "M1: LSL by register value 256 (mod 256 = 0) leaves the value unchanged" $
      fst (computeShift (ArgR R1) (LSL (ArgR R2))
                        (mkRF [(R1,0x1234),(R2,256)]) blankStatusRegister) @?= 0x1234

  , testCase "M2: ASR by register 33 of 0x80000000 should set C = bit 31 (True)" $
      carry (snd (computeShift (ArgR R1) (ASR (ArgR R2))
                               (mkRF [(R1, minBound), (R2, 33)]) blankStatusRegister)) @?= True

  , testCase "M3: ASR by register holding -5 (Rs[7:0]=251) of 0x100 should be 0" $
      fst (computeShift (ArgC 0x100) (ASR (ArgR R2))
                        (mkRF [(R2, -5)]) blankStatusRegister) @?= (0 :: Int32)
  ]

--------------------------------------------------------------------------------
-- ALU — condition codes
--------------------------------------------------------------------------------

conditionCodes :: TestTree
conditionCodes = testGroup "ALU — condition codes (checkCondition)"
  [ testCase "EQ when Z set"            $ checkCondition EQ (blankStatusRegister {zero=True})                       @?= True
  , testCase "NE false when Z set"      $ checkCondition NE (blankStatusRegister {zero=True})                       @?= False
  , testCase "GE when N==V"             $ checkCondition GE (blankStatusRegister {negative=True, overflow=True})    @?= True
  , testCase "LT when N/=V"             $ checkCondition LT (blankStatusRegister {negative=True, overflow=False})   @?= True
  , testCase "GT when !Z && N==V"       $ checkCondition GT (blankStatusRegister {negative=True, overflow=True})    @?= True
  , testCase "HI when C && !Z"          $ checkCondition HI (blankStatusRegister {carry=True, zero=False})          @?= True
  , testCase "LS when !C"               $ checkCondition LS (blankStatusRegister {carry=False})                     @?= True

  , testCase "H7: checkCondition NV should be False" $
      checkCondition NV blankStatusRegister @?= False
  ]

--------------------------------------------------------------------------------
-- ALU — multiply
--------------------------------------------------------------------------------

multiplyGroup :: TestTree
multiplyGroup = testGroup "ALU — multiply"
  [ testCase "MUL R0 = R1 * R2" $
      get (fst (compute (MUL AL NoS R0 (ArgR R1) (ArgR R2))
                        (mkRF [(R1,6),(R2,7)]) blankStatusRegister)) R0 @?= 42
  , testCase "SMULL: (-2^31) * 2 = -2^32 (lo=0, hi=-1)" $ do
      let (rf',_) = compute (SMULL AL NoS R2 R3 (ArgR R0) (ArgR R1))
                            (mkRF [(R0, minBound), (R1, 2)]) blankStatusRegister
      get rf' R2 @?= 0
      get rf' R3 @?= (-1)

  , testCase "H8: SMLAL 1*1 + 0x80000000 should leave hi-word = 0" $ do
      let (rf',_) = compute (SMLAL AL NoS R2 R3 (ArgR R0) (ArgR R1))
                            (mkRF [(R0,1),(R1,1),(R2,minBound),(R3,0)]) blankStatusRegister
      get rf' R3 @?= 0
  ]

--------------------------------------------------------------------------------
-- Util & status-register helpers
--------------------------------------------------------------------------------

utilHelpers :: TestTree
utilHelpers = testGroup "Util & status-register helpers"
  [ testCase "isOverflow 0x7FFFFFFF + 1 = True"  $ isOverflow maxBound 1 @?= True
  , testCase "isOverflow 1 + 1 = False"          $ isOverflow 1 1        @?= False
  , testCase "isCarry (+) 1 1 = False"           $ isCarry (+) 1 1       @?= False

  , testCase "C3: isCarry (+) (-1) 1 should be True (0xFFFFFFFF + 1 carries)" $
      isCarry (+) (-1) 1 @?= True

  , testCase "L5: fromConstant . toConstant round-trips the N/Z/C/V flags" $ do
      let sr  = blankStatusRegister {negative=True, zero=False, carry=True, overflow=True}
          sr' = fromConstant (toConstant sr)
      (negative sr', zero sr', carry sr', overflow sr') @?= (True, False, True, True)
      toConstant sr @?= (-1342177280 :: Int32)

  , testCase "L7: bitmask 32 wraps to 0xFFFFFFFF (full-width mask)" $
      bitmask 32 @?= (maxBound :: Word32)
  ]

--------------------------------------------------------------------------------
-- Memory (big-endian, internally consistent)
--------------------------------------------------------------------------------

memoryGroup :: TestTree
memoryGroup = testGroup "Memory"
  [ testCase "word round-trip" $
      getWord (writeWord blankMemory 0 0xDEADBEEF) 0 @?= 0xDEADBEEF
  , testProperty "writeWord/getWord round-trip" $
      \(w :: Word32) -> getWord (writeWord blankMemory 0 w) 0 === w
  , testProperty "writeByte/getByte round-trip" $
      \(a :: Word32) (b :: Word8) -> getByte (writeByte blankMemory a b) a === b

  , testCase "M15: getWord does an unrotated straddling big-endian read at an unaligned address (REVIEW M15)" $
      getWord (writeWord blankMemory 0 0xDEADBEEF) 1 @?= (0xADBEEF00 :: Word32)
  ]

--------------------------------------------------------------------------------
-- Instruction & register representation (pure queries on the data types)
--------------------------------------------------------------------------------

representation :: TestTree
representation = testGroup "Instruction & register representation"
  [ testCase "C4: getS (ADC ...) should be NoS" $
      getS (ADC AL NoS R0 (ArgR R1) (ArgR R2) NoShift) @?= NoS
  , testCase "C4: getS (BIC ...) should be NoS" $
      getS (BIC AL NoS R0 (ArgR R1) (ArgR R2) NoShift) @?= NoS

  , testCase "H15: show (UMULL ...) should produce a non-empty string, not crash" $
      (length (show (UMULL AL NoS R0 R1 (ArgR R2) (ArgR R3))) > 0) @?= True

  , testCase "M10: show on LDM with an empty register list should not crash" $
      (length (show (LDM AL IA (ArgR R0) NoUpdate [])) >= 0) @?= True

  , testCase "M12: getCondition on a UMULL returns its condition" $
      getCondition (UMULL AL NoS R0 R1 (ArgR R2) (ArgR R3)) @?= AL

  , testCase "M13: getCondition HALT should be a total value, not undefined" $
      getCondition HALT @?= AL

  , testCase "M17: fromEnum SP should equal fromEnum R13 (SP aliases r13)" $
      fromEnum SP @?= fromEnum R13
  ]

--------------------------------------------------------------------------------
-- Encoder / decoder round-trip
--------------------------------------------------------------------------------

encodeDecode :: TestTree
encodeDecode = testGroup "Encoder / decoder round-trip"
  [ testCase "MOV immediate round-trips" $
      (roundTrip (MOV AL NoS R0 (ArgC 42) NoShift) == Just (MOV AL NoS R0 (ArgC 42) NoShift)) @?= True
  , testCase "B round-trips" $
      (roundTrip (B AL (ArgC 4)) == Just (B AL (ArgC 4))) @?= True
  , testCase "BX round-trips (canonical SBO encoding)" $
      (roundTrip (BX AL (ArgR R5)) == Just (BX AL (ArgR R5))) @?= True

  , testCase "H10: encode then decode UMULL should yield a UMULL" $
      isUMULL (roundTrip (UMULL AL NoS R0 R1 (ArgR R2) (ArgR R3))) @?= True

  , testCase "H11: SUB (reg-shift, S=0) should round-trip" $
      let i = SUB AL NoS R0 (ArgR R1) (ArgR R2) (LSL (ArgR R3))
      in (roundTrip i == Just i) @?= True

  , testCase "H12: register-shifted TEQ should round-trip (not decode as BX)" $
      let i = TEQ AL (ArgR R1) (ArgR R2) (LSL (ArgR R3))
      in (roundTrip i == Just i) @?= True

  , testCase "H13: register-offset LDR should round-trip" $
      let i = LDR AL (ArgR R0) (RegPreIndex (ArgR R1) (ArgR R2) (LSL (ArgC 0)) NoUpdate Up)
      in (roundTrip i == Just i) @?= True

  , testCase "H14: LDMEA should decode to a decreasing-before mode" $
      ldmAddr (roundTrip (LDM AL EA (ArgR R0) NoUpdate [R1,R2,R3])) @?= Just DB

  , testCase "M7: encoding with SP destination equals encoding with R13" $
      serialiseInstruction (MOV AL NoS SP (ArgC 42) NoShift)
        @?= serialiseInstruction (MOV AL NoS R13 (ArgC 42) NoShift)

  , testCase "M8: instruction with condition HS round-trips (HS aliases CS)" $
      roundTrip (MOV HS NoS R0 (ArgC 42) NoShift) @?= Just (MOV CS NoS R0 (ArgC 42) NoShift)

  , testCase "M11: round-tripping an HS-conditioned MOV yields the HS/CS-equivalent condition" $
      (getCondition <$> roundTrip (MOV HS NoS R0 (ArgC 42) NoShift)) @?= Just CS

  , testCase "S14: an LDM register list containing PC round-trips to its canonical R15 (alias normalised)" $
      let regsOf (Just (LDM _ _ _ _ rs)) = Just rs
          regsOf _                       = Nothing
      in regsOf (roundTrip (LDM AL IA (ArgR R0) NoUpdate [PC])) @?= Just [R15]
  ]

--------------------------------------------------------------------------------
-- Decoder — unsupported encodings & scope boundaries
--
-- These pin the CURRENT behaviour for ARM features the emulator does not
-- implement: the words decode to Junk/HALT rather than to the real instruction.
--------------------------------------------------------------------------------

decoderScope :: TestTree
decoderScope = testGroup "Decoder — unsupported encodings & scope boundaries"
  [ testCase "S1: a SWI word currently decodes to JunkInstruction (SWI unimplemented)" $
      decode (Just (BL.pack (chunkWord32 (0xEF00002A :: Word32)))) @?= Just JunkInstruction

  , testCase "S2: an MSR-encoded word (0xE328F000) decodes to Junk (MRS/MSR unimplemented)" $
      decode (Just (BL.pack [0xE3, 0x28, 0xF0, 0x00])) @?= Just JunkInstruction

  , testCase "S3: an ARMv4T LDRH encoding is not decoded as any load/store (unsupported)" $
      let ldrhWord = 0xE1D010B4 :: Word32
          decoded  = decode (Just (BL.pack (chunkWord32 ldrhWord)))
          isLoadStore m = case m of
            Just (LDR  _ _ _) -> True
            Just (LDRB _ _ _) -> True
            Just (STR  _ _ _) -> True
            Just (STRB _ _ _) -> True
            _                 -> False
      in isLoadStore decoded @?= False

  , testCase "S11: a word with condition field NV (0b1111) decodes to HALT" $
      (case decode (Just (BL.pack (chunkWord32 0xF0000000))) of
         Just HALT -> True
         _         -> False) @?= True
  ]

--------------------------------------------------------------------------------
-- CPU — pipeline & branches
--
-- M4 (incPC word-aligns PC) pins current, arguably-defensible behaviour rather
-- than a contested "correct" value.
--------------------------------------------------------------------------------

cpuPipeline :: TestTree
cpuPipeline = testGroup "CPU — pipeline & branches"
  [ testCase "R15 reads as instruction+8 (pipeline offset)" $ do
      let prog = [MOV AL NoS R1 (ArgR R15) NoShift, HALT]
      final <- execStateT run (mkMachine [] (loadProgram prog))
      get (registers final) R1 @?= 8

  , testCase "H2: a taken B executes the instruction AT the target" $ do
      -- B at addr 0 targets addr 4 (PC reads as 0+8; (-1)<<2 = -4; 8-4 = 4).
      let prog = [ B AL (ArgC (-1))
                 , MOV AL NoS R0 (ArgC 99) NoShift
                 , HALT ]
      final <- execStateT run (mkMachine [] (loadProgram prog))
      get (registers final) R0 @?= 99

  , testCase "H2b: a taken B flushes the pipeline when target == current+12 (skip-2)" $ do
      -- target = 0+8 + (1<<2) = 12, so the two MOVs at 4 and 8 must be squashed.
      -- The -4 compensation leaves PC unchanged here, so the flush must be explicit.
      let prog = [ B AL (ArgC 1)
                 , MOV AL NoS R0 (ArgC 1) NoShift
                 , MOV AL NoS R1 (ArgC 1) NoShift
                 , MOV AL NoS R2 (ArgC 7) NoShift
                 , HALT ]
      final <- execStateT run (mkMachine [] (loadProgram prog))
      (get (registers final) R0, get (registers final) R1, get (registers final) R2) @?= (0, 0, 7)

  , testCase "H2c: a taken BX also flushes the pipeline when target == current+12" $ do
      let prog = [ BX AL (ArgR R3)
                 , MOV AL NoS R0 (ArgC 1) NoShift
                 , MOV AL NoS R1 (ArgC 1) NoShift
                 , MOV AL NoS R2 (ArgC 7) NoShift
                 , HALT ]
      final <- execStateT run (mkMachine [(R3,12)] (loadProgram prog))
      (get (registers final) R0, get (registers final) R1, get (registers final) R2) @?= (0, 0, 7)

  , testCase "H9: BX to 0x1001 should mask bit 0 (PC = 0x1000 - 4)" $ do
      m1 <- execStateT (execute' (BX AL (ArgR R1))) (mkMachine [(R1,0x1001)] blankMemory)
      get (registers m1) PC @?= 0xFFC

  , testCase "M4: incPC word-aligns PC, so 0x1002 increments to 0x1004 (REVIEW M4)" $
      get (registers (incPC (mkMachine [(PC, 0x1002)] blankMemory))) PC @?= 0x1004

  , testCase "S4: executing a JunkInstruction throws (no undefined-instruction trap)" $ do
      r <- try (execStateT (execute' JunkInstruction) (mkMachine [] blankMemory) >>= evaluate)
      case (r :: Either SomeException Machine) of
        Left _  -> return ()
        Right _ -> assertFailure "expected executing JunkInstruction to throw"
  ]

--------------------------------------------------------------------------------
-- Block data transfer (LDM/STM execution)
--------------------------------------------------------------------------------

blockTransfer :: TestTree
blockTransfer = testGroup "Block data transfer (LDM/STM execution)"
  [ testCase "C5: STM IA of 4 regs writes the 3rd register to base+8" $ do
      let m0 = mkMachine [(R0,100),(R1,11),(R2,22),(R3,33),(R4,44)] blankMemory
      m1 <- execStateT (execute' (STM AL IA (ArgR R0) NoUpdate [R1,R2,R3,R4])) m0
      getWord (memory m1) 108 @?= 33

  , testCase "L3: STMEA (directly constructed) stores like STMIA (3rd reg at base+8)" $ do
      let m0 = mkMachine [(R0,100),(R1,11),(R2,22),(R3,33)] blankMemory
      m1 <- execStateT (execute' (STM AL EA (ArgR R0) NoUpdate [R1,R2,R3])) m0
      getWord (memory m1) 108 @?= 33

  , testCase "S7: STM DA with a descending register list still maps lowest register to lowest address" $ do
      let m0 = mkMachine [(R0,100),(R1,11),(R2,22),(R3,33)] blankMemory
      m1 <- execStateT (execute' (STM AL DA (ArgR R0) NoUpdate [R3,R2,R1])) m0
      getWord (memory m1) 92 @?= 11

  , testCase "S8: STM with R15 in list stores PC+12 (visible-PC value + 4)" $ do
      let m0 = mkMachine [(R0,200),(R1,11),(R15,0x1000)] blankMemory
      m1 <- execStateT (execute' (STM AL IA (ArgR R0) NoUpdate [R1,R15])) m0
      getWord (memory m1) 204 @?= 0x1004

  , testCase "STM drops None from the register list (matches the encoder, robust to the Enum)" $ do
      let m0 = mkMachine [(R0,100),(R1,11),(R2,22)] blankMemory
      m1 <- execStateT (execute' (STM AL IA (ArgR R0) NoUpdate [None, R1, R2])) m0
      (getWord (memory m1) 100, getWord (memory m1) 104) @?= (11, 22)
  ]
