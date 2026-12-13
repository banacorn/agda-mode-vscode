module SolveOne where

data N : Set where
  z : N
  s : N → N

f : N → N
f z = z
f (s n) = n

data T : N → Set where
  t : (n : N) → T n

x : T (f (s z))
x = t {!  !}
