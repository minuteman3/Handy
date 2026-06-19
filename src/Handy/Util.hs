{-# Language GADTs #-}

module Handy.Util where

import Data.Int (Int32)
import Data.Word (Word8,Word32,Word64)
import Data.Bits
import Prelude hiding (EQ,GT,LT)

bitmask :: Int -> Word32
bitmask i = 2^i - 1

isCarry :: (Word64 -> Word64 -> Word64) -> Int32 -> Int32 -> Bool
isCarry op a b = result `testBit` 32
                 where a' = fromIntegral (fromIntegral a :: Word32) :: Word64
                       b' = fromIntegral (fromIntegral b :: Word32) :: Word64
                       result = a' `op` b' :: Word64

isOverflow :: Int32 -> Int32 -> Bool
isOverflow a b = signum a == signum b && signum a /= signum (a + b)

-- Subtraction overflow tested on the sign bit, not 'signum': 'negate b'
-- (the old approach) wraps for b = INT_MIN, and signum treats 0 as a third sign.
isOverflowSub :: Int32 -> Int32 -> Int32 -> Bool
isOverflowSub a b result =
    (a `testBit` 31) /= (b `testBit` 31) && (a `testBit` 31) /= (result `testBit` 31)

chunkWord32 :: Word32 -> [Word8]
chunkWord32 word = map fromIntegral [a,b,c,d] where a = word `shiftR` 24
                                                    b = (word `shiftR` 16) .&. bitmask 8
                                                    c = (word `shiftR` 8)  .&. bitmask 8
                                                    d = word .&. bitmask 8
