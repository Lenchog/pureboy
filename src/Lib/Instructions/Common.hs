{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Lib.Instructions.Common (OpCodes, step) where

import Conversion
import Data.Aeson
import Data.Char
import Data.Map (Map, (!))
import Data.Word
import Debug.Trace
import GHC.Generics
import Lib.ArithmeticTarget
import Lib.CPU
import Lib.Instructions.Add
import Lib.Instructions.Sub
import Lib.Registers
import Numeric

data Instruction = Instruction
  { mnemonic :: !String,
    length :: !Word8,
    cycles :: ![Word8],
    flags :: ![String],
    addr :: !String,
    group :: !String,
    operand1 :: Maybe ArithmeticTarget,
    operand2 :: Maybe ArithmeticTarget
  }
  deriving (Show, Generic)

instance FromJSON Instruction

data OpCodes = OpCodes
  { unprefixed :: Map String Instruction,
    cbprefixed :: Map String Instruction
  }
  deriving (Show, Generic)

instance FromJSON OpCodes

step :: CPU -> [Word8] -> OpCodes -> String
step cpu bus opcodes = do
  let (unstepped_cpu, new_bus) = execute instruction cpu bus
  let new_cpu = unstepped_cpu {pc = pc unstepped_cpu + fromIntegral instruction.length}
  trace (show (instruction)) (pure ())
  trace ("process counter: " ++ show (pc new_cpu)) (show (pc new_cpu))
  step new_cpu new_bus opcodes
  where
    instruction = get_instruction (pc cpu) bus opcodes

get_instruction :: Word16 -> [Word8] -> OpCodes -> Instruction
get_instruction pc bus opcodes =
  unprefixed_opcodes ! hexByte
  where
    byte = bus !! (convert pc)
    hexByte = int2Hex byte
    unprefixed_opcodes = unprefixed opcodes

int2Hex :: Word8 -> [Char]
int2Hex n
  | Prelude.length hex < 2 = "0x0" ++ hex
  | otherwise = "0x" ++ hex
  where
    hex = showIntAtBase 16 intToDigit n ""

execute :: Instruction -> CPU -> [Word8] -> (CPU, [Word8])
execute (Instruction mnemonic i_length cycles flags addr group op1 op2) cpu bus = case mnemonic of
  "ADC" -> (add cpu op1 op2 True, bus)
  "ADD" -> (add cpu op1 op2 False, bus)
  "SBC" -> (sub cpu op1 op2 True True, bus)
  "SUB" -> (sub cpu op1 op2 False True, bus)
  "CP" -> (sub cpu op1 op2 False False, bus)
  "LD" -> load op1 op2 cpu bus
  "XOR" -> (xor cpu op1 op2, bus)
  _ -> error (mnemonic ++ (showTarget op1) ++ (showTarget op2) ++ " not defined")

showTarget :: Maybe ArithmeticTarget -> [Char]
showTarget (Just target) = " " ++ show target
showTarget Nothing = ""

xor :: CPU -> Maybe ArithmeticTarget -> Maybe ArithmeticTarget -> CPU
xor cpu op1 op2 = cpu

load :: Maybe ArithmeticTarget -> Maybe ArithmeticTarget -> CPU -> [Word8] -> (CPU, [Word8])
load (Just target) (Just op2) cpu bus = case target of
  SingleTarget t -> (write8 val8 t (cpu), bus)
  DoubleTarget t -> (write16 val16 t (cpu), bus)
  StackPointer -> (cpu {sp = val16}, bus)
  _ -> error ("LD target not found: " ++ show target)
  where
    val8 = read8 op2 cpu
    val16 = read16 op2 cpu
load _ _ _ _ = error "unexpected args for load"
