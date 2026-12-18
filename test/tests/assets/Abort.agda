module Abort where

open import Agda.Builtin.Equality

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

one : ℕ
one = {! zero !}

two : ℕ
two = {! suc zero !}
