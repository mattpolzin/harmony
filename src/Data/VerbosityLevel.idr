module Data.VerbosityLevel

public export
data VerbosityLevel = Verbosity Nat

export
noLogging : VerbosityLevel
noLogging = Verbosity 0

export
normalLogging : VerbosityLevel
normalLogging = Verbosity 1
