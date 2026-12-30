module GoalCommands where

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

empty : ℕ → ℕ
empty y = {!   !}

filled : ℕ → ℕ
filled y = {! y !}
