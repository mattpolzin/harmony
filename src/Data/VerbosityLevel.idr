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
Eq VerbosityLevel where
  (Verbosity k) == (Verbosity j) = k == j

public export
Ord VerbosityLevel where
  (Verbosity k) < (Verbosity j) = k < j

public export
data NotNone : VerbosityLevel -> Type where
  NN : (v : VerbosityLevel) -> So (v > VerbosityLevel.none) => NotNone v
