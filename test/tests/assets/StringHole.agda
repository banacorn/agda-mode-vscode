module StringHole where

open import Agda.Builtin.String
open import Agda.Builtin.Equality

f : "?0" ≡ "?0"
f = {!   !}
