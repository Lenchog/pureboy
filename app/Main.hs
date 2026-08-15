module Main (main) where

import Lib

main :: IO ()
main = do
  let freg = FlagsRegisters False False False False
  let reg = Registers 1 0 1 0 0 freg 0 0
  let result = execute (Add C) reg
  print $ (a result)

-- output 2
