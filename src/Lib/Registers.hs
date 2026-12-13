module Lib.Registers
  ( Registers (..),
    FlagsRegisters (..),
    target2Register,
    target2DblRegister,
    get_double_reg,
    set_bc,
    set_de,
    set_hl,
  )
where

import Conversion
import Data.Bits
import Data.Word
import Lib.ArithmeticTarget

-- import Lib.DoubleRegister

data Registers = Registers
  { a :: !Word8,
    b :: !Word8,
    c :: !Word8,
    d :: !Word8,
    e :: !Word8,
    f :: !FlagsRegisters,
    h :: !Word8,
    l :: !Word8
  }
  deriving (Show, Eq)

data FlagsRegisters = FlagsRegisters
  { zero :: !Bool,
    sub_flag :: !Bool,
    half_carry :: !Bool,
    carry :: !Bool
  }
  deriving (Show, Eq)

zero_flag_byte_position = 7

subtract_flag_byte_position = 6

half_carry_flag_byte_position = 5

carry_flag_byte_position = 4

target2Register :: SingleTarget -> Registers -> Word8
target2Register t reg = case t of
  A -> a reg
  B -> b reg
  C -> c reg
  D -> d reg
  E -> e reg
  H -> h reg
  L -> l reg

target2DblRegister :: DoubleTarget -> Registers -> Word16
target2DblRegister BC reg = get_bc reg
target2DblRegister DE reg = get_de reg
target2DblRegister HL reg = get_hl reg

freg2Int :: FlagsRegisters -> Word8
freg2Int freg =
  (bool2Int (zero freg))
    .<<. zero_flag_byte_position
    .|. (bool2Int (sub_flag freg))
      .<<. subtract_flag_byte_position
    .|. (bool2Int (half_carry freg))
      .<<. half_carry_flag_byte_position
    .|. (bool2Int (carry freg))
      .<<. carry_flag_byte_position

int2Freg :: Word8 -> FlagsRegisters
int2Freg i =
  FlagsRegisters {zero = zero, sub_flag = subtract, half_carry = half_carry, carry = carry}
  where
    zero = ((i .>>. zero_flag_byte_position) .&. 1) /= 0
    subtract = ((i .>>. subtract_flag_byte_position) .&. 1) /= 0
    half_carry = ((i .>>. half_carry_flag_byte_position) .&. 1) /= 0
    carry = ((i .>>. carry_flag_byte_position) .&. 1) /= 0

-- for bc, hl etc. two registers are specified with `ArithmeticTargets`
get_double_reg :: SingleTarget -> SingleTarget -> Registers -> Word16
get_double_reg i j reg = ((convert $ (target2Register i reg)) .<<. 8) .|. (convert $ (target2Register j reg))

-- don't think I can do this any more generically, so just splits into ints and then other fns manage it
set_double_reg :: Word16 -> (Word8, Word8)
set_double_reg value =
  (i_new, j_new)
  where
    i_new = fromIntegral ((value .&. 0xFF00) .>>. 8)
    j_new = fromIntegral value .&. 0xFF

get_bc reg = get_double_reg B C reg

get_hl reg = get_double_reg H L reg

get_de reg = get_double_reg D E reg

set_bc bc reg =
  reg {b = b_new, c = c_new}
  where
    (b_new, c_new) = set_double_reg bc

set_de de reg =
  reg {d = d_new, e = e_new}
  where
    (d_new, e_new) = set_double_reg de

set_hl hl reg =
  reg {h = h_new, l = l_new}
  where
    (h_new, l_new) = set_double_reg hl

bool2Int bool
  | bool = 1
  | otherwise = 0
