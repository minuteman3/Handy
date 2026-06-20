{-# LANGUAGE GADTs, ScopedTypeVariables, RankNTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Executable specification for the Handy ARM7TDMI emulator.
--
-- Tests are grouped by SUBSYSTEM (ALU, barrel shifter, condition codes,
-- multiply, memory, encode/decode, CPU/pipeline, block transfer, …) rather than
-- by when they were written. A test name beginning with a finding ID (C1, H3,
-- M1, S7, …) is a regression test for that REVIEW.md finding: the defect has
-- been fixed, so the test turns RED if it is ever reintroduced. Names without an
-- ID assert behaviour that was always correct.
--
-- Several blanket properties (encode/decode round-trip, totality of 'show' and
-- 'getCondition', the condition-code spec, and the carry/overflow helpers) now
-- subsume what used to be one example per finding. Where that happened the
-- property names the finding IDs it covers, so the cross-reference to REVIEW.md
-- survives the deletion of the individual cases.
--
-- Run with:  cabal test   (or: cabal run handy-tests)

module Main (main) where

import Prelude hiding (EQ, LT, GT)

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
  ( testProperty, (===), Arbitrary(..), Gen
  , oneof, elements, choose, sublistOf, frequency, conjoin, withMaxSuccess )

import Data.Int  (Int32)
import Data.Word (Word8, Word32)
import Data.Bits (rotateR)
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

-- | The decode mode of an LDM, for the H14 stack-alias normalisation test.
ldmAddr :: Maybe Instruction -> Maybe AddressingModeMulti
ldmAddr (Just (LDM _ a _ _ _)) = Just a
ldmAddr _                      = Nothing

--------------------------------------------------------------------------------
-- Generators
--
-- 'Arbitrary Instruction' produces only the CANONICAL forms the decoder emits,
-- because the round-trip property below requires roundTrip i == Just i and the
-- codec is symmetric: it never yields NV/HS/LO conditions (they become
-- HALT/CS/CC), the stack-alias multi modes, the SP/LR/PC register aliases, a
-- register operand with 'NoShift' (that decodes to 'LSL #0'), or 'ROR #0'
-- (that decodes to 'RRX'). Generating any of those would fail the property by
-- spelling, not by a real codec bug.
--------------------------------------------------------------------------------

allRegs :: [Register]
allRegs = [R0,R1,R2,R3,R4,R5,R6,R7,R8,R9,R10,R11,R12,R13,R14,R15]

-- Conditions the decoder can emit (NV -> HALT, HS/LO -> CS/CC are excluded).
canonicalConditions :: [Condition]
canonicalConditions = [EQ,NE,CS,CC,MI,PL,VS,VC,HI,LS,GE,LT,GT,LE,AL]

-- Every condition, including the aliases, for the totality/spec properties.
allConditions :: [Condition]
allConditions = canonicalConditions ++ [NV, HS, LO]

genReg :: Gen Register
genReg = elements allRegs

genCond :: Gen Condition
genCond = elements canonicalConditions

genS :: Gen S
genS = elements [NoS, S]

genUpdate :: Gen UpdateReg
genUpdate = elements [NoUpdate, Update]

genDir :: Gen OffsetDir
genDir = elements [Down, Up]

genMulti :: Gen AddressingModeMulti
genMulti = elements [IA, IB, DA, DB]

-- A directly-encodable data-processing immediate: an 8-bit value rotated right
-- by an even amount (the only operand2 immediates ARM can represent). Sampling
-- the rotated subspace, not just 0..255, exercises makeImm/evaluateImm.
genImmOperand :: Gen Int32
genImmOperand = do v <- choose (0, 255) :: Gen Int
                   k <- choose (0, 15)  :: Gen Int
                   pure ((fromIntegral v :: Int32) `rotateR` (2 * k))

genImm12 :: Gen Int32         -- load/store immediate offset (12-bit field)
genImm12 = fromIntegral <$> (choose (0, 4095) :: Gen Int)

genShAmt :: Gen Int32         -- immediate shift amount (5-bit field)
genShAmt = fromIntegral <$> (choose (0, 31) :: Gen Int)

genBranchOff :: Gen Int32     -- 24-bit branch field (decoder does not sign-extend)
genBranchOff = fromIntegral <$> (choose (0, 0xFFFFFF) :: Gen Int)

-- Ascending, duplicate-free register lists (often empty), matching the order
-- the decoder reconstructs from the 16-bit mask.
genRegList :: Gen [Register]
genRegList = frequency [(1, pure []), (5, sublistOf allRegs)]

-- Canonical immediate shifts: 'LSL #0' is the no-shift form, and ROR avoids 0
-- because 'ROR #0' decodes to 'RRX'.
genImmShift :: Gen (ShiftOp Constant)
genImmShift = oneof
  [ LSL . ArgC <$> genShAmt
  , LSR . ArgC <$> genShAmt
  , ASR . ArgC <$> genShAmt
  , ROR . ArgC . fromIntegral <$> (choose (1, 31) :: Gen Int)
  , pure RRX
  ]

genRegShift :: Gen (ShiftOp Register)
genRegShift = oneof
  [ LSL . ArgR <$> genReg
  , LSR . ArgR <$> genReg
  , ASR . ArgR <$> genReg
  , ROR . ArgR <$> genReg
  ]

-- Operand2 + shift for the data-processing/compare/move family: either a
-- rotated immediate (then NoShift) or a register with an immediate- or
-- register-specified shift. 'mk' is the constructor applied up to operand2.
genOp2 :: (forall a b. Argument a -> ShiftOp b -> Instruction) -> Gen Instruction
genOp2 mk = oneof
  [ (\v    -> mk (ArgC v) (NoShift :: ShiftOp Constant)) <$> genImmOperand
  , (\r sh -> mk (ArgR r) sh) <$> genReg <*> genImmShift
  , (\r sh -> mk (ArgR r) sh) <$> genReg <*> genRegShift
  ]

genAddrMain :: Gen AddressingModeMain
genAddrMain = do
  rn <- genReg
  oneof
    [ ImmPreIndex  (ArgR rn) . ArgC <$> genImm12 <*> genUpdate <*> genDir
    , RegPreIndex  (ArgR rn) . ArgR <$> genReg <*> genImmShift <*> genUpdate <*> genDir
    , ImmPostIndex (ArgR rn) . ArgC <$> genImm12 <*> genDir
    , RegPostIndex (ArgR rn) . ArgR <$> genReg <*> genImmShift <*> genDir
    ]

instance Arbitrary Instruction where
  arbitrary = oneof
    [ genDataProc, genCompare, genMov, genMultiply
    , genBranch, genLoadStore, genBlock, pure HALT ]

genDataProc :: Gen Instruction
genDataProc = do
  cond <- genCond; s <- genS; dest <- genReg; rn <- genReg
  oneof
    [ genOp2 (\o sh -> ADD cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> SUB cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> RSB cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> AND cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> ORR cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> EOR cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> BIC cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> ADC cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> SBC cond s dest (ArgR rn) o sh)
    , genOp2 (\o sh -> RSC cond s dest (ArgR rn) o sh)
    ]

genCompare :: Gen Instruction
genCompare = do
  cond <- genCond; rn <- genReg
  oneof
    [ genOp2 (\o sh -> CMP cond (ArgR rn) o sh)
    , genOp2 (\o sh -> CMN cond (ArgR rn) o sh)
    , genOp2 (\o sh -> TST cond (ArgR rn) o sh)
    , genOp2 (\o sh -> TEQ cond (ArgR rn) o sh)
    ]

genMov :: Gen Instruction
genMov = do
  cond <- genCond; s <- genS; dest <- genReg
  oneof
    [ genOp2 (\o sh -> MOV cond s dest o sh)
    , genOp2 (\o sh -> MVN cond s dest o sh)
    ]

genMultiply :: Gen Instruction
genMultiply = do
  cond <- genCond; s <- genS
  d1 <- genReg; d2 <- genReg; r1 <- genReg; r2 <- genReg; r3 <- genReg
  oneof
    [ pure (MUL   cond s d1 (ArgR r1) (ArgR r2))
    , pure (MLA   cond s d1 (ArgR r1) (ArgR r2) (ArgR r3))
    , pure (SMULL cond s d1 d2 (ArgR r1) (ArgR r2))
    , pure (SMLAL cond s d1 d2 (ArgR r1) (ArgR r2))
    , pure (UMULL cond s d1 d2 (ArgR r1) (ArgR r2))
    , pure (UMLAL cond s d1 d2 (ArgR r1) (ArgR r2))
    ]

genBranch :: Gen Instruction
genBranch = do
  cond <- genCond
  oneof
    [ (B  cond . ArgC) <$> genBranchOff
    , (BL cond . ArgC) <$> genBranchOff
    , (BX cond . ArgR) <$> genReg
    ]

genLoadStore :: Gen Instruction
genLoadStore = do
  cond <- genCond; reg <- genReg; addrm <- genAddrMain
  ctor <- elements [LDR, LDRB, STR, STRB]
  pure (ctor cond (ArgR reg) addrm)

genBlock :: Gen Instruction
genBlock = do
  cond <- genCond; rn <- genReg; u <- genUpdate; regs <- genRegList; m <- genMulti
  ctor <- elements [LDM, STM]
  pure (ctor cond m (ArgR rn) u regs)

instance Arbitrary StatusRegister where
  arbitrary = do
    n <- arbitrary; z <- arbitrary; c <- arbitrary; v <- arbitrary
    pure blankStatusRegister { negative = n, zero = z, carry = c, overflow = v }

-- The ARMv4T condition-code spec, written independently of checkCondition so the
-- property is a genuine cross-check rather than a mirror of the implementation.
conditionSpec :: Condition -> StatusRegister -> Bool
conditionSpec cond sr = case cond of
  EQ -> zero sr
  NE -> not (zero sr)
  CS -> carry sr
  HS -> carry sr
  CC -> not (carry sr)
  LO -> not (carry sr)
  MI -> negative sr
  PL -> not (negative sr)
  VS -> overflow sr
  VC -> not (overflow sr)
  HI -> carry sr && not (zero sr)
  LS -> not (carry sr) || zero sr
  GE -> negative sr == overflow sr
  LT -> negative sr /= overflow sr
  GT -> not (zero sr) && (negative sr == overflow sr)
  LE -> zero sr || (negative sr /= overflow sr)
  AL -> True
  NV -> False

-- Int32 reinterpreted as its unsigned 32-bit value, widened to avoid wraparound.
u32 :: Int32 -> Integer
u32 x = toInteger (fromIntegral x :: Word32)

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
  [ -- One property replaces the per-condition examples (EQ/NE/GE/LT/GT/HI/LS and
    -- H7 NV): it checks every condition, including the HS/LO aliases, against the
    -- spec across all 16 flag states rather than one state apiece.
    testProperty "checkCondition matches the ARMv4T spec for every condition and flag state (covers EQ/NE/GE/LT/GT/HI/LS and H7)" $
      withMaxSuccess 1000 $ \sr ->
        conjoin [ checkCondition c sr === conditionSpec c sr | c <- allConditions ]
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
  [ -- These two properties subsume the isOverflow/isCarry examples (and C3): the
    -- spec sides are computed in Integer arithmetic, so they cross-check the
    -- wrapping 32-bit implementation across every operand pair, not just a few.
    testProperty "isCarry (+) matches the unsigned 33-bit carry-out (covers C3)" $
      withMaxSuccess 1000 $ \(a :: Int32) (b :: Int32) ->
        isCarry (+) a b === (u32 a + u32 b > 0xFFFFFFFF)

  , testProperty "isOverflow matches signed 32-bit add overflow" $
      withMaxSuccess 1000 $ \(a :: Int32) (b :: Int32) ->
        isOverflow a b === (let s = toInteger a + toInteger b
                            in s > toInteger (maxBound :: Int32) || s < toInteger (minBound :: Int32))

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

  -- Totality properties over the whole instruction space subsume the single
  -- show/getCondition examples: the generator covers UMULL (H15/M12), the empty
  -- LDM/STM register list (M10) and HALT (M13), and forces each result.
  , testProperty "show is total for every instruction (covers H15 UMULL and M10 empty LDM/STM)" $
      withMaxSuccess 1000 $ \i -> length (show (i :: Instruction)) >= 0

  , testProperty "getCondition is total and yields a real condition (covers M12 UMULL and M13 HALT)" $
      withMaxSuccess 1000 $ \i -> getCondition i `elem` allConditions

  , testCase "M17: fromEnum SP should equal fromEnum R13 (SP aliases r13)" $
      fromEnum SP @?= fromEnum R13
  ]

--------------------------------------------------------------------------------
-- Encoder / decoder round-trip
--------------------------------------------------------------------------------

encodeDecode :: TestTree
encodeDecode = testGroup "Encoder / decoder round-trip"
  [ -- The headline property replaces the per-instruction round-trip examples
    -- (MOV/B/BX and H10 UMULL, H11 reg-shift SUB, H12 reg-shift TEQ, H13
    -- reg-offset LDR): 'Arbitrary Instruction' generates exactly the canonical
    -- forms, and every one must satisfy decode . encode == Just.
    testProperty "encode . decode is the identity for every canonical instruction (covers MOV/B/BX, H10, H11, H12, H13)" $
      withMaxSuccess 1000 $ \i -> roundTrip i === Just i

  -- The cases below are NOT identities — they assert the specific
  -- canonicalisation the decoder performs — so the generator above deliberately
  -- avoids them and they stay as explicit examples.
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

  , testCase "H18: serialising a JunkInstruction throws (an undecodable word has no canonical encoding)" $ do
      r <- try (evaluate (serialiseInstruction JunkInstruction))
      case (r :: Either SomeException Word32) of
        Left _  -> return ()
        Right _ -> assertFailure "expected serialiseInstruction JunkInstruction to throw"

  , testCase "H19: serialising a shifted immediate operand throws (immediates carry no shift field)" $ do
      r <- try (evaluate (serialiseInstruction (MOV AL NoS R0 (ArgC 5) (LSL (ArgC 2)))))
      case (r :: Either SomeException Word32) of
        Left _  -> return ()
        Right _ -> assertFailure "expected serialising a shifted immediate to throw"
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
