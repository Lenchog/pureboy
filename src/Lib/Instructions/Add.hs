module Lib.Instructions.Add
  ( add,
  )
where

import Data.Bits
import Data.Word
import Lib.Registers

add :: Word8 -> Registers -> Bool -> Registers
add i reg should_carry = do
  case should_carry && carry freg of
    False -> reg {a = new_value, f = freg}
    True -> reg {a = new_value + 1, f = freg}
  where
    (new_value, did_overflow) = overflowingAdd (a reg) i
    freg = addFreg new_value did_overflow reg i

overflowingAdd :: Word8 -> Word8 -> (Word8, Bool)
overflowingAdd x y =
  (result, overflow)
  where
    result = x + y
    overflow = result < x

addFreg :: Word8 -> Bool -> Registers -> Word8 -> FlagsRegisters
addFreg new_value did_overflow reg i =
  FlagsRegisters
    { zero = new_value == 0,
      sub_flag = False,
      carry = did_overflow,
      half_carry = (a reg .&. 0xF) + (i .&. 0xF) > 0xF
    }
