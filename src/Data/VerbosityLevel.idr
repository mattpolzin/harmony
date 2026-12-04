module Data.VerbosityLevel

import public Data.So

%default total

public export
data VerbosityLevel = Verbosity Nat

public export
none : VerbosityLevel
none = Verbosity 0

public export
normal : VerbosityLevel
normal = Verbosity 1

public export
verbose : VerbosityLevel
verbose = Verbosity 2

public export
tedious : VerbosityLevel
tedious = Verbosity 3

export
Show VerbosityLevel where
  show (Verbosity 0) = "none"
  show (Verbosity 1) = "normal"
  show (Verbosity 2) = "verbose"
  show (Verbosity 3) = "tedious"
  show (Verbosity k) = "tedious"

public export
Eq VerbosityLevel where
  (Verbosity k) == (Verbosity j) = k == j

public export
Ord VerbosityLevel where
  (Verbosity k) < (Verbosity j) = k < j

public export
data NotNone : VerbosityLevel -> Type where
  NN : (v : VerbosityLevel) -> So (v > VerbosityLevel.none) => NotNone v

