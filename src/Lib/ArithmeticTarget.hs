{-# LANGUAGE DeriveGeneric #-}

module Lib.ArithmeticTarget
  ( ArithmeticTarget (..),
    SingleTarget (..),
    DoubleTarget (..),
  )
where

import Data.Aeson
import qualified Data.Text as T
import Data.Word
import GHC.Generics

-- import Lib.DoubleRegister

data ArithmeticTarget
  = SingleTarget SingleTarget
  | DoubleTarget DoubleTarget
  | Immediate Word8
  | Immediate16 Word16
  | IndirectHL
  | IndirectHLPlus
  | IndirectHLMinus
  | IndirectBC
  | IndirectDE
  | IndirectC
  | IndirectA8
  | IndirectA16
  | RegisterAF
  | StackPointer
  | Label String
  | Unknown String
  deriving (Show, Generic)

data SingleTarget = A | B | C | D | E | H | L
  deriving (Show, Generic)

data DoubleTarget = BC | DE | HL
  deriving (Show, Generic)

-- can be form B: SingleTarget, BC: DoubleTarget, d8: Word8, d16: Word16, (BC), (a8), (a16)
instance FromJSON ArithmeticTarget where
  parseJSON (String s) = pure $ parseArithmeticTarget s
  parseJSON _ = fail "Expected a string"

-- disclaimer this is AI. Didn't see any point in rewriting
parseArithmeticTarget s =
  let str = T.unpack s
   in case str of
        "A" -> SingleTarget A
        "B" -> SingleTarget B
        "C" -> SingleTarget C
        "D" -> SingleTarget D
        "E" -> SingleTarget E
        "H" -> SingleTarget H
        "L" -> SingleTarget L
        "BC" -> DoubleTarget BC
        "DE" -> DoubleTarget DE
        "HL" -> DoubleTarget HL
        "AF" -> RegisterAF
        "SP" -> StackPointer
        '(' : r -> parseIndirect (takeWhile (/= ')') r)
        "d8" -> Immediate 0
        "d16" -> Immediate16 0
        "a8" -> IndirectA8
        "a16" -> IndirectA16
        "r8" -> Label "r8"
        _ -> Label str

parseIndirect :: String -> ArithmeticTarget
parseIndirect s = case s of
  "HL" -> IndirectHL
  "HL+" -> IndirectHLPlus
  "HL-" -> IndirectHLMinus
  "BC" -> IndirectBC
  "DE" -> IndirectDE
  "C" -> IndirectC
  "a8" -> IndirectA8
  "a16" -> IndirectA16
  _ -> Unknown ("(" ++ s ++ ")")

-- where
-- Unknown (Just (Object d)) = Unknown <$> d .: "name" <*> d .: "value"

instance FromJSON SingleTarget

instance FromJSON DoubleTarget
