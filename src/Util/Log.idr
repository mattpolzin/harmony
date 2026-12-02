module Util.Log

import Data.Config
import Data.VerbosityLevel

import Util

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Render.Terminal

%default total

-- logging with explicit verbosity level set, not taking it from the config
namespace Explicit
  export
  log : HasIO io => (configuredLevel : VerbosityLevel) -> (logLevel : VerbosityLevel) -> NotNone logLevel => String -> io ()
  log c v str =
    if v <= c then putStrLn str else pure ()

export
log : Config => HasIO io => (v : VerbosityLevel) -> NotNone v => String -> io ()
log @{config} = log config.verbosity

export
logDoc : Config => HasIO io => (v : VerbosityLevel) -> NotNone v => Doc AnsiStyle -> io ()
logDoc @{config} v doc =
  if v <= config.verbosity then renderIO doc else pure ()

