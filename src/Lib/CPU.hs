{-# LANGUAGE DeriveGeneric #-}

module Lib.CPU (CPU (..), read8, write8, write16, read16) where

import Data.Word
import Lib.ArithmeticTarget
import Lib.Registers

data CPU = CPU
  { registers :: Registers,
    pc :: Word16,
    sp :: Word16
  }

-- maybe needs to be refactored
write8 :: Word8 -> SingleTarget -> CPU -> CPU
write8 val target cpu = case target of
  A -> cpu {registers = r {a = val}}
  B -> cpu {registers = r {b = val}}
  C -> cpu {registers = r {c = val}}
  D -> cpu {registers = r {d = val}}
  E -> cpu {registers = r {e = val}}
  H -> cpu {registers = r {h = val}}
  L -> cpu {registers = r {l = val}}
  where
    r = registers cpu

write16 :: Word16 -> DoubleTarget -> CPU -> CPU
write16 val target cpu = case target of
  BC -> cpu {registers = set_bc val r}
  DE -> cpu {registers = set_de val r}
  HL -> cpu {registers = set_hl val r}
  where
    r = registers cpu

read8 :: ArithmeticTarget -> CPU -> Word8
read8 target cpu = case (read' target cpu) of
  (Left t) -> t
  (Right t) -> error (show t ++ "should be 8 bit, but is unsupported")

read16 :: ArithmeticTarget -> CPU -> Word16
read16 target cpu = case (read' target cpu) of
  (Right t) -> t
  (Left t) -> error (show t ++ "should be 16 bit, but is unsupported")

read' :: ArithmeticTarget -> CPU -> (Either Word8 Word16)
read' (SingleTarget r) cpu = Left (target2Register r (registers cpu))
read' (DoubleTarget r) cpu = Right (target2DblRegister r (registers cpu))
read' (Immediate i) _ = Left i
read' (Immediate16 i) _ = Right i
read' _ _ = error "target not supported"
