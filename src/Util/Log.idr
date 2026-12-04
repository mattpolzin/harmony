module Util.Log

import Data.Config
import public Data.VerbosityLevel

import Util

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Render.Terminal

%default total

-- logging with explicit verbosity level set, not taking it from the config
namespace Explicit
  export
  log : HasIO io => (configuredLevel : VerbosityLevel) -> (logLevel : VerbosityLevel) -> NotNone logLevel => {default True newline : Bool} -> Lazy String -> io ()
  log c v str =
    if v <= c then putStrLn str else pure ()

export
log : Config => HasIO io => (v : VerbosityLevel) -> NotNone v => {default True newline : Bool} -> Lazy String -> io ()
log @{config} v {newline} = log config.verbosity v {newline}

export
logDoc : Config => HasIO io => (v : VerbosityLevel) -> NotNone v => Lazy (Doc AnsiStyle) -> io ()
logDoc @{config} v doc =
  if v <= config.verbosity then renderIO doc else pure ()

