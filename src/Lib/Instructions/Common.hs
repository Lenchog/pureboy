module Lib.Instructions.Common
  ( execute,
    Instruction (ADD, ADC),
  )
where

import Lib.ArithmeticTarget
import Lib.Instructions.Add
import Lib.Instructions.Sub
import Lib.Registers

data Instruction = ADD ArithmeticTarget | ADC ArithmeticTarget

execute :: Instruction -> Registers -> Registers
execute (ADC (DoubleTarget HL)) reg =
  error "TODO pointers"
execute (ADC (DoubleTarget _)) reg =
  error "TODO 16bit"
execute (ADC (Immediate16 _)) reg =
  error "TODO 16bit"
execute (ADC (Immediate i)) reg = add i reg True
execute (ADC (SingleTarget r)) reg =
  add i reg True
  where
    i = target2Register r reg
execute (ADD (SingleTarget r)) reg =
  add i reg False
  where
    i = target2Register r reg
execute (ADD (Immediate i)) reg = add i reg False
execute (ADD (DoubleTarget HL)) reg =
  error "TODO pointers"
execute (ADD (DoubleTarget _)) reg =
  error "TODO 16bit"
execute (ADD (Immediate16 _)) reg =
  error "TODO 16bit"
