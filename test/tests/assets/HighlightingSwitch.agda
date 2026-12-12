module HighlightingSwitch where

data ℕ : Set where
  zero : ℕ
  suc  : ℕ → ℕ

one : ℕ
one = suc zero

two : ℕ
two = suc {! !}

three : ℕ
three = _
