module RefinePatternLambda where

data Bool : Set where
  true false : Bool

not : Bool → Bool
not true = false
not false = true

intro : Bool → Bool
intro = {!   !}

introPattern : Bool → Bool
introPattern = {!   !}

refine : Bool → Bool
refine = {! not !}

refinePattern : Bool → Bool
refinePattern = {! not !}
