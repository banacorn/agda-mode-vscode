module GiveForce where

data Bool : Set where
  true false : Bool

forced : Bool → Bool
forced x = {! forced x !}

checked : Bool → Bool
checked x = {! checked x !}
