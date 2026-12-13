module Lib.Instructions.Sub (sub) where

import Data.Bits
import Data.Word
import Lib.ArithmeticTarget
import Lib.CPU
import Lib.Registers

underflowingSub :: Word8 -> Word8 -> (Word8, Bool)
underflowingSub x y =
  (result, underflow)
  where
    result = x - y
    underflow = result > x

subFreg :: Word8 -> Bool -> Registers -> Word8 -> FlagsRegisters
subFreg new_value did_underflow reg i =
  FlagsRegisters
    { zero = new_value == 0,
      sub_flag = True,
      carry = did_underflow,
      half_carry = (a reg .&. 0xF) - (i .&. 0xF) < 0
    }

sub :: CPU -> Maybe ArithmeticTarget -> Maybe ArithmeticTarget -> Bool -> Bool -> CPU
sub cpu (Just target1) target2 should_carry keep_result =
  let result = if (should_carry && carry freg) then new_value - 1 else new_value
   in if keep_result
        then write8 result target (pcinc cpu {registers = (reg {f = freg})})
        else pcinc cpu {registers = (reg {f = freg})}
  where
    reg = registers cpu
    (new_value, did_underflow) = underflowingSub (a reg) i
    freg = subFreg new_value did_underflow reg i
    i = read8 target1 cpu
    target = case target2 of
      (Just (SingleTarget t)) -> t
      Nothing -> A
      _ -> error "unexpected val"
sub _ _ _ _ _ = error "unexpected sub args"
