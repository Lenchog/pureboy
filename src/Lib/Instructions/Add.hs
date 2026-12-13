module Lib.Instructions.Add
  ( add,
  )
where

import Data.Bits
import Data.Word
import Lib.ArithmeticTarget
import Lib.CPU
import Lib.Registers

add :: CPU -> Maybe ArithmeticTarget -> Maybe ArithmeticTarget -> Bool -> CPU
add cpu target1 (Just target2) should_carry =
  let result = if (should_carry && carry freg) then new_value + 1 else new_value
   in write8 result target (pcinc cpu {registers = ((registers cpu) {a = result, f = freg})})
  where
    (new_value, did_overflow) = overflowingAdd (a (registers cpu)) i
    freg = addFreg new_value did_overflow (registers cpu) i
    i = read8 target2 cpu
    target = case target1 of
      (Just (SingleTarget t)) -> t
      Nothing -> A
      _ -> error "unexpected val"
add _ _ _ _ = error "unexpected args for add"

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
