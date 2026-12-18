module AbortOther where

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

three : ℕ
three = {! zero !}
