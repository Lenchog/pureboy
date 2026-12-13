module Main (main) where

import Data.Aeson
import qualified Data.ByteString.Lazy as BS
import Lib.CPU
import Lib.Instructions.Common
import Lib.Registers

getJson :: IO BS.ByteString
getJson = BS.readFile "./opcodes.json"

empty_freg :: FlagsRegisters
empty_freg = FlagsRegisters False False False False

zero_reg :: Registers
zero_reg = Registers 0 0 0 0 0 empty_freg 0 0

-- taken from library
fromRight :: Either [Char] b -> b
fromRight (Left err) = error err
fromRight (Right x) = x

main :: IO ()
main = do
  let rom_file = "tetris.gb"
  raw_bootix <- BS.readFile "bootix_dmg.bin"
  raw_rom <- BS.readFile rom_file
  let bootix = BS.unpack raw_bootix
  let rom = BS.unpack raw_rom
  raw <- (eitherDecode <$> getJson) :: IO (Either String OpCodes)
  let opcodes = fromRight raw
  let cpu = CPU {registers = zero_reg, pc = 0, sp = 0}
  let bus = bootix ++ rom ++ repeat 0

  let boot_bus = step cpu bus opcodes

  print boot_bus
