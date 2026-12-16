module AutoAll where

data ℕ : Set where
  Z : ℕ
  S : ℕ → ℕ

data ⊥ : Set where

record _×_ (A B : Set) : Set where
  constructor _,_
  field
    fst : A
    snd : B

f : ℕ → ℕ
f n = {!   !}

pair : {A B : Set} → A → B → A × B
pair a b = {!   !}

stuck : ⊥
stuck = {!   !}

g : {A B : Set} → (A → B) → A → B
g h x = {!   !}
