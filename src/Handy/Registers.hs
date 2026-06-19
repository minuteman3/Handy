module Handy.Registers (
    get,
    set,
    blankRegisterFile,
    RegisterFile,
    Register(R0,
             R1,
             R2,
             R3,
             R4,
             R5,
             R6,
             R7,
             R8,
             R9,
             R10,
             R11,
             R12,
             R13,
             R14,
             R15,
             SP,
             LR,
             PC,
             None
             )
) where

import Data.Int (Int32)

data Register = R0
              | R1
              | R2
              | R3
              | R4
              | R5
              | R6
              | R7
              | R8
              | R9
              | R10
              | R11
              | R12
              | R13
              | R14
              | R15
              | SP
              | LR
              | PC
              | None
              deriving (Show, Eq)

-- Derived Enum would number SP/LR/PC/None 16-19; instead SP/LR/PC must alias
-- r13/r14/r15 so encode (fromEnum) and decode (toEnum) agree on a 4-bit field.
instance Enum Register where
    fromEnum R0  = 0
    fromEnum R1  = 1
    fromEnum R2  = 2
    fromEnum R3  = 3
    fromEnum R4  = 4
    fromEnum R5  = 5
    fromEnum R6  = 6
    fromEnum R7  = 7
    fromEnum R8  = 8
    fromEnum R9  = 9
    fromEnum R10 = 10
    fromEnum R11 = 11
    fromEnum R12 = 12
    fromEnum R13 = 13
    fromEnum R14 = 14
    fromEnum R15 = 15
    fromEnum SP  = 13
    fromEnum LR  = 14
    fromEnum PC  = 15
    fromEnum None = 0

    toEnum 0  = R0
    toEnum 1  = R1
    toEnum 2  = R2
    toEnum 3  = R3
    toEnum 4  = R4
    toEnum 5  = R5
    toEnum 6  = R6
    toEnum 7  = R7
    toEnum 8  = R8
    toEnum 9  = R9
    toEnum 10 = R10
    toEnum 11 = R11
    toEnum 12 = R12
    toEnum 13 = R13
    toEnum 14 = R14
    toEnum 15 = R15
    toEnum n  = error ("Register.toEnum: out of range: " ++ show n)

data RegisterFile = RegisterFile {
    _r0  :: Int32,
    _r1  :: Int32,
    _r2  :: Int32,
    _r3  :: Int32,
    _r4  :: Int32,
    _r5  :: Int32,
    _r6  :: Int32,
    _r7  :: Int32,
    _r8  :: Int32,
    _r9  :: Int32,
    _r10 :: Int32,
    _r11 :: Int32,
    _r12 :: Int32,
    _r13 :: Int32,
    _r14 :: Int32,
    _r15 :: Int32
} deriving (Show)

blankRegisterFile :: RegisterFile
blankRegisterFile = RegisterFile { _r0=0
                                 , _r1=0
                                 , _r2=0
                                 , _r3=0
                                 , _r4=0
                                 , _r5=0
                                 , _r6=0
                                 , _r7=0
                                 , _r8=0
                                 , _r9=0
                                 , _r10=0
                                 , _r11=0
                                 , _r12=0
                                 , _r13=0
                                 , _r14=0
                                 , _r15=0
                                 }


get :: RegisterFile -> Register -> Int32
get rf r = case r of
             R0  -> _r0 rf
             R1  -> _r1 rf
             R2  -> _r2 rf
             R3  -> _r3 rf
             R4  -> _r4 rf
             R5  -> _r5 rf
             R6  -> _r6 rf
             R7  -> _r7 rf
             R8  -> _r8 rf
             R9  -> _r9 rf
             R10 -> _r10 rf
             R11 -> _r11 rf
             R12 -> _r12 rf
             R13 -> _r13 rf
             R14 -> _r14 rf
             R15 -> _r15 rf
             SP  -> _r13 rf
             LR  -> _r14 rf
             PC  -> _r15 rf
             None -> 0

set :: RegisterFile -> Register -> Int32 -> RegisterFile
set rf r v = case r of
                 R0  -> rf {_r0=v}
                 R1  -> rf {_r1=v}
                 R2  -> rf {_r2=v}
                 R3  -> rf {_r3=v}
                 R4  -> rf {_r4=v}
                 R5  -> rf {_r5=v}
                 R6  -> rf {_r6=v}
                 R7  -> rf {_r7=v}
                 R8  -> rf {_r8=v}
                 R9  -> rf {_r9=v}
                 R10 -> rf {_r10=v}
                 R11 -> rf {_r11=v}
                 R12 -> rf {_r12=v}
                 R13 -> rf {_r13=v}
                 R14 -> rf {_r14=v}
                 R15 -> rf {_r15=v}
                 SP  -> rf {_r13=v}
                 LR  -> rf {_r14=v}
                 PC  -> rf {_r15=v}
                 None -> rf
