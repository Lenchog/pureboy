module Lib
  ( execute,
    ArithmeticTarget (C),
    Instruction (Add),
    Registers (Registers, a, c),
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

data Instruction = Add ArithmeticTarget | Sub ArithmeticTarget

data ArithmeticTarget = A | B | C | D | E | H | L

overflowingAdd :: Word8 -> Word8 -> Word8
overflowingAdd a b
  | a + b < 255 = a + b
  | otherwise = a + b - 255

add :: Registers -> Word8 -> Word8
add reg i = overflowingAdd (a reg) i

execute :: Instruction -> Registers -> Registers
execute (Add C) reg = do
  let value = c reg
  let new_value = add reg value
  reg {a = new_value}

freg2Int :: FlagsRegisters -> Word8
freg2Int freg =
  (bool_to_int (zero freg)) .<<. zero_flag_byte_position
    .|. (bool_to_int (sub_flag freg)) .<<. subtract_flag_byte_position
    .|. (bool_to_int (half_carry freg)) .<<. half_carry_flag_byte_position
    .|. (bool_to_int (carry freg)) .<<. carry_flag_byte_position

int2Freg :: Word8 -> FlagsRegisters
int2Freg i = do
  let zero = ((i .>>. zero_flag_byte_position) .&. 1) /= 0
  let subtract = ((i .>>. subtract_flag_byte_position) .&. 1) /= 0
  let half_carry = ((i .>>. half_carry_flag_byte_position) .&. 1) /= 0
  let carry = ((i .>>. carry_flag_byte_position) .&. 1) /= 0
  FlagsRegisters {zero = zero, sub_flag = subtract, half_carry = half_carry, carry = carry}

bool_to_int bool
  | bool = 1
  | otherwise = 0

get_bc :: Registers -> Word16
get_bc reg = ((convert $ b reg) .<<. 8) .|. (convert $ c reg)

set_bc :: Registers -> Word16 -> Registers
set_bc reg i = do
  let b_new = fromIntegral ((i .&. 0xFF00) .>>. 8)
  let c_new = fromIntegral i .&. 0xFF
  reg {b = b_new, c = c_new}
