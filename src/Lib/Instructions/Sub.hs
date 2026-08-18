module Lib.Instructions.Sub
  ( sub,
  )
where

import Data.Bits
import Data.Word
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

sub :: Word8 -> Registers -> Bool -> Registers
sub i reg should_carry =
  reg {a = new_value, f = freg}
  where
    (new_value, did_underflow) = underflowingSub (a reg) i
    freg = subFreg new_value did_underflow reg i
