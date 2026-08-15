module Lib
  ( execute,
    ArithmeticTarget (B, C),
    Instruction (ADD),
    Registers (Registers, a, b, c),
    FlagsRegisters (FlagsRegisters),
  )
where

import Conversion
import Data.Bits
import Data.Word

zero_flag_byte_position = 7

subtract_flag_byte_position = 6

half_carry_flag_byte_position = 5

carry_flag_byte_position = 4

data Registers = Registers
  { a :: Word8,
    b :: Word8,
    c :: Word8,
    d :: Word8,
    e :: Word8,
    f :: FlagsRegisters,
    h :: Word8,
    l :: Word8
  }

data FlagsRegisters = FlagsRegisters
  { zero :: Bool,
    sub_flag :: Bool,
    half_carry :: Bool,
    carry :: Bool
  }

data Instruction = ADD ArithmeticTarget | ADC ArithmeticTarget

data ArithmeticTarget = A | B | C | D | E | H | L

overflowingAdd :: Word8 -> Word8 -> (Word8, Bool)
overflowingAdd a b
  | a + b < 255 = (a + b, False)
  | otherwise = (a + b - 255, True)

addFreg new_value did_overflow reg i =
  FlagsRegisters
    { zero = new_value == 0,
      sub_flag = False,
      carry = did_overflow,
      half_carry = (a reg .&. 0xF) + (i .&. 0xF) > 0xF -- lowkey have no idea what this means 15/08/26
    }

execute :: Instruction -> Registers -> Registers
execute (ADD r) reg = do
  let i = target2Register r reg
  let (new_value, did_overflow) = overflowingAdd (a reg) i
  let freg = addFreg new_value did_overflow reg i
  reg {a = new_value, f = freg}
execute (ADC r) reg = do
  let i = target2Register r reg
  let (new_value, did_overflow) = overflowingAdd (a reg) i
  let freg = addFreg new_value did_overflow reg i
  case carry freg of
    False -> reg {a = new_value, f = freg}
    True -> reg {a = new_value + 1, f = freg}

target2Register :: ArithmeticTarget -> Registers -> Word8
target2Register A reg = (a reg)
target2Register B reg = (b reg)
target2Register C reg = (c reg)
target2Register D reg = (d reg)
target2Register E reg = (e reg)
target2Register H reg = (h reg)
target2Register L reg = (l reg)

freg2Int :: FlagsRegisters -> Word8
freg2Int freg =
  (bool2Int (zero freg)) .<<. zero_flag_byte_position
    .|. (bool2Int (sub_flag freg)) .<<. subtract_flag_byte_position
    .|. (bool2Int (half_carry freg)) .<<. half_carry_flag_byte_position
    .|. (bool2Int (carry freg)) .<<. carry_flag_byte_position

int2Freg :: Word8 -> FlagsRegisters
int2Freg i = do
  let zero = ((i .>>. zero_flag_byte_position) .&. 1) /= 0
  let subtract = ((i .>>. subtract_flag_byte_position) .&. 1) /= 0
  let half_carry = ((i .>>. half_carry_flag_byte_position) .&. 1) /= 0
  let carry = ((i .>>. carry_flag_byte_position) .&. 1) /= 0
  FlagsRegisters {zero = zero, sub_flag = subtract, half_carry = half_carry, carry = carry}

bool2Int bool
  | bool = 1
  | otherwise = 0

-- for bc, hl etc. two registers are specified with `ArithmeticTargets`
get_double_reg :: ArithmeticTarget -> ArithmeticTarget -> Registers -> Word16
get_double_reg i j reg = ((convert $ (target2Register i reg) .<<. 8) .|. (convert $ (target2Register j reg)))

-- don't think I can do this any more generically, so just splits into ints and then other fns manage it
set_double_reg :: Word16 -> (Word8, Word8)
set_double_reg value = do
  let i_new = fromIntegral ((value .&. 0xFF00) .>>. 8)
  let j_new = fromIntegral value .&. 0xFF
  (i_new, j_new)

get_bc reg = get_double_reg B C reg

get_hl reg = get_double_reg H L reg

get_de reg = get_double_reg D E reg

set_bc bc reg = do
  let (b_new, c_new) = set_double_reg bc
  reg {b = b_new, c = c_new}

set_de de reg = do
  let (d_new, e_new) = set_double_reg de
  reg {d = d_new, e = e_new}

set_hl hl reg = do
  let (h_new, l_new) = set_double_reg hl
  reg {h = h_new, l = l_new}
