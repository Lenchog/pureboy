module Main (main) where

import Lib

main :: IO ()
main = do
  let freg = FlagsRegisters False False False False
  let reg = Registers 1 2 1 0 0 freg 0 0
  let result = execute (Add B) reg
  print $ (a result)

-- output 2
