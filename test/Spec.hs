-- import Control.Exception (evaluate)
import Lib
import Test.Hspec

empty_freg :: FlagsRegisters
empty_freg = FlagsRegisters False False False False

basic_reg :: Registers
basic_reg = Registers 0 1 2 3 4 empty_freg 5 6

overflow_reg :: Registers
overflow_reg = Registers 255 1 0 0 0 empty_freg 0 0

dont_overflow_reg :: Registers
dont_overflow_reg = Registers 254 1 0 0 0 empty_freg 0 0

half_carry_reg :: Registers
half_carry_reg = Registers 15 1 0 0 0 empty_freg 0 0

dont_half_carry_reg :: Registers
dont_half_carry_reg = Registers 14 1 0 0 0 empty_freg 0 0

main :: IO ()
main = hspec $ do
  describe "ADD A, r8" $ do
    let add_b reg = execute (ADD (SingleTarget B)) reg
    add_tests add_b
  describe "ADD A, n8" $ do
    let increment_one reg = execute (ADD (Immediate 1)) reg
    add_tests increment_one
  describe "ADC A, r8" $ do
    let add_b reg = execute (ADC (SingleTarget B)) reg
    adc_tests add_b
  describe "ADC A, n8" $ do
    let increment_one reg = execute (ADC (Immediate 1)) reg
    adc_tests increment_one

add_tests :: (Registers -> Registers) -> Spec
add_tests add = do
  add_values_tests add
  add_flags_tests add

adc_tests :: (Registers -> Registers) -> Spec
adc_tests add = do
  adc_values_tests add
  add_flags_tests add

add_values_tests :: (Registers -> Registers) -> Spec
add_values_tests add = do
  it "ADDs n8 to register A" $ do
    a (add basic_reg) `shouldBe` 1
  it "overflows correctly" $ do
    a (add overflow_reg) `shouldBe` 0
  it "does not overflow when it's not supposed to" $ do
    a (add dont_overflow_reg) `shouldBe` 255

adc_values_tests :: (Registers -> Registers) -> Spec
adc_values_tests add = do
  it "ADDs n8 to register A" $ do
    a (add basic_reg) `shouldBe` 1
  it "overflows correctly" $ do
    a (add overflow_reg) `shouldBe` 1
  it "does not overflow when it's not supposed to" $ do
    a (add dont_overflow_reg) `shouldBe` 255

add_flags_tests :: (Registers -> Registers) -> Spec
add_flags_tests add = do
  it "sets correct flags for the F register when empty" $ do
    f (add basic_reg) `shouldBe` empty_freg
  it "sets correct flags for the F register when overflowing" $ do
    f (add overflow_reg) `shouldBe` FlagsRegisters {zero = True, sub_flag = False, carry = True, half_carry = True}
  it "sets correct flags for the F register when almost overflowing" $ do
    f (add dont_overflow_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = False, carry = False, half_carry = False}
  it "sets correct flags for the F register when half carrying" $ do
    f (add half_carry_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = False, carry = False, half_carry = True}
  it "sets correct flags for the F register when almost half carrying" $ do
    f (add dont_half_carry_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = False, carry = False, half_carry = False}
