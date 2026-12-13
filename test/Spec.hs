-- import Control.Exception (evaluate)
import Lib.ArithmeticTarget
import Lib.Instructions.Common
import Lib.Registers
import Test.Hspec

empty_freg :: FlagsRegisters
empty_freg = FlagsRegisters False False False False

zero_reg :: Registers
zero_reg = Registers 0 0 0 0 0 empty_freg 0 0

full_reg :: Registers
full_reg = Registers 255 255 255 255 255 empty_freg 255 255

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
  describe "sub A, r8" $ do
    let sub_b reg = execute (SUB (SingleTarget B)) reg
    sub_tests sub_b
  describe "sub A, n8" $ do
    let increment_one reg = execute (SUB (Immediate 1)) reg
    sub_tests increment_one
  describe "SBC A, r8" $ do
    let sub_b reg = execute (SBC (SingleTarget B)) reg
    sbc_tests sub_b
  describe "SBC A, n8" $ do
    let increment_one reg = execute (SBC (Immediate 1)) reg
    sbc_tests increment_one

  describe "target2Register" $ do
    it "Converts an ArithmeticTarget and Registers to the contents of its Register" $ do
      let result = target2Register A basic_reg
      result `shouldBe` 0

  describe "Get double register" $ do
    it "Reads BC correctly" $ do
      let result = get_double_reg B C basic_reg
      result `shouldBe` 258
    it "Reads DE correctly" $ do
      let result = get_double_reg D E basic_reg
      result `shouldBe` 772
    it "Reads empty correctly" $ do
      let result = get_double_reg B C zero_reg
      result `shouldBe` 0
    it "Reads full correctly" $ do
      let result = get_double_reg B C full_reg
      result `shouldBe` 65535
  describe "Set double register" $ do
    it "Sets BC correctly" $ do
      let result = set_bc 1000 basic_reg
      result `shouldBe` basic_reg {b = 3, c = 232}
    it "Sets DE correctly" $ do
      let result = set_de 1000 basic_reg
      result `shouldBe` basic_reg {d = 3, e = 232}
    it "Sets HL correctly" $ do
      let result = set_hl 1000 basic_reg
      result `shouldBe` basic_reg {h = 3, l = 232}
    it "Sets empty correctly" $ do
      let result = set_bc 0 basic_reg
      result `shouldBe` basic_reg {b = 0, c = 0}
    it "Sets full correctly" $ do
      let result = set_bc 65535 basic_reg
      result `shouldBe` basic_reg {b = 255, c = 255}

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

sub_tests :: (Registers -> Registers) -> Spec
sub_tests sub = do
  sub_values_tests sub
  sub_flags_tests sub

sbc_tests :: (Registers -> Registers) -> Spec
sbc_tests sub = do
  sbc_values_tests sub
  sub_flags_tests sub

sub_values_tests :: (Registers -> Registers) -> Spec
sub_values_tests sub = do
  it "subs n8 to register A" $ do
    a (sub basic_reg) `shouldBe` 1
  it "overflows correctly" $ do
    a (sub overflow_reg) `shouldBe` 0
  it "does not overflow when it's not supposed to" $ do
    a (sub dont_overflow_reg) `shouldBe` 255

sbc_values_tests :: (Registers -> Registers) -> Spec
sbc_values_tests sub = do
  it "subs n8 to register A" $ do
    a (sub basic_reg) `shouldBe` 1
  it "overflows correctly" $ do
    a (sub overflow_reg) `shouldBe` 1
  it "does not overflow when it's not supposed to" $ do
    a (sub dont_overflow_reg) `shouldBe` 255

sub_flags_tests :: (Registers -> Registers) -> Spec
sub_flags_tests sub = do
  it "sets correct flags for the F register when empty" $ do
    f (sub basic_reg) `shouldBe` empty_freg
  it "sets correct flags for the F register when overflowing" $ do
    f (sub overflow_reg) `shouldBe` FlagsRegisters {zero = True, sub_flag = True, carry = True, half_carry = True}
  it "sets correct flags for the F register when almost overflowing" $ do
    f (sub dont_overflow_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = True, carry = False, half_carry = False}
  it "sets correct flags for the F register when half carrying" $ do
    f (sub half_carry_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = True, carry = False, half_carry = True}
  it "sets correct flags for the F register when almost half carrying" $ do
    f (sub dont_half_carry_reg) `shouldBe` FlagsRegisters {zero = False, sub_flag = True, carry = False, half_carry = False}
