module Lib.ArithmeticTarget
  ( ArithmeticTarget (..),
    SingleTarget (..),
    DoubleTarget (..),
  )
where

import Conversion
import Data.Bits
import Data.Word

-- import Lib.DoubleRegister

data ArithmeticTarget = SingleTarget SingleTarget | DoubleTarget DoubleTarget | Immediate Word8 | Immediate16 Word16

data SingleTarget = A | B | C | D | E | H | L

data DoubleTarget = BC | DE | HL
