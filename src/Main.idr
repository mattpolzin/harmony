module Main

import Debug.Trace

import Commands
import Commands.Help

import Data.Config
import Data.Either
import Data.Promise
import Data.PullRequest
import Data.String
import Data.User
import Data.Fuel
import Data.VerbosityLevel

import AppVersion
import Config
import FFI.GitHub
import FFI.Jira
import FFI.Terminal
import JSON.Parser
import System
import System.File
import System.Git
import Util
import Util.Log

import ShellCompletion

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Render.Terminal

%default total

exitError : HasIO io => 
            String 
         -> io a
exitError err =
  do stderrColors <- isTTY stderr
     if stderrColors
          then ignore $ fPutStrLn stderr . renderString . layoutPretty defaultLayoutOptions . annotate (color Red) . pretty $ trim err
          else ignore $ fPutStrLn stderr err
     exitFailure

configureJira : Config => IO (Maybe Jira)
configureJira @{config} = do
  Just jiraToken <- pure $ !(getEnv "JIRA_API_TOKEN") <|> !(getEnv "ATLASSIAN_API_TOKEN") <|> (expose <$> config.jiraPAT)
    | Nothing => pure Nothing
  Just jiraUser <- pure $ !(getEnv "JIRA_USERNAME") <|> !(getEnv "ATLASSIAN_USERNAME") <|> config.jiraUser
    | Nothing => pure Nothing
  Just jiraDomain <- pure $ !(getEnv "JIRA_BASE_URL") <|> !(getEnv "ATLASSIAN_BASE_URL") <|> config.jiraDomain
    | Nothing => pure Nothing

  Just <$> jira jiraUser jiraToken jiraDomain

||| IMPORTANT: This does not result in waiting for the promise to resolve prior
||| to any subsequent IO operations to be executed which can be very confusing.
||| Best to make resolve'' the last IO operation for any given code path. If
||| you need to continue with IO after a resolve'', use resolve' instead and
||| pass the subsequent IO operations as the first argument.
resolve'' : Promise' () -> IO ()
resolve'' = resolve' pure exitError

covering
shellCompletion : (envGithubPAT : Maybe String)
               -> CompletionStyle
               -> (subcommand : String)
               -> (curWord : String) 
               -> (prevWord : String) 
               -> IO ()
shellCompletion envPAT completionStyle subcommand curWord prevWord = 
  resolve'' $ do
    cs <- completions
    putStr (encodeForShell completionStyle cs)
  where
    trivialCompletions : Maybe (List String)
    trivialCompletions =
      cmdOpts completionStyle subcommand curWord prevWord

    ffiCompletions : IO (Maybe (List String))
    ffiCompletions =
      ffiOpts completionStyle subcommand curWord prevWord

    gitCompletions : Config => Lazy Octokit -> Promise' (List String)
    gitCompletions gh =
      githubOpts gh completionStyle subcommand curWord prevWord

    jiraCompletions : Config => Lazy Jira -> Promise' (List String)
    jiraCompletions jira =
      jiraOpts jira completionStyle subcommand curWord prevWord

    completions : Promise' (List String)
    completions = do
      let Nothing = trivialCompletions
        | Just cs => pure cs
      Nothing <- liftIO ffiCompletions
        | Just cs => pure cs
      Right config <- loadConfig none False False maximumLayoutWidth Nothing
        | Left _ => pure []
      let [] = configuredOpts completionStyle subcommand curWord prevWord
        | cs => pure cs
      Just pat <- pure $ envPAT <|> expose <$> config.githubPAT
        | Nothing => pure []
      [] <- gitCompletions !(liftIO $ octokit pat config.apiBaseUrl)
        | cs => pure cs
      Just jira <- liftIO configureJira
        | Nothing => pure []
      jiraCompletions jira

||| Handle commands that require both configuration and
||| authentication.
handleAuthenticatedArgs : Config => Octokit => 
                          List String 
                       -> Promise' ()

-- internal-use commands for forking process:
handleAuthenticatedArgs ["upstreamPrs", "--json", branch] = do
  prChain <- upstreamPrsJsonStr (limit 10) branch
  putStr prChain
-- handleAuthenticatedArgs ["downstreamPrs", "--json", branch] = do
--   prChain <- downstreamPrsJsonStr (limit 10) branch
--   putStr prChain
handleAuthenticatedArgs @{config} ["reviews", "--json", prNumber] =
  whenJust (parsePositive prNumber) $ \pr => do
    reviewsJsonStr <- listPullReviewsJsonStr config.org config.repo pr
    putStr reviewsJsonStr
handleAuthenticatedArgs @{config} ["pulls", "--json", stateFilter, pageLimit, page] =
  let args : Maybe (Maybe GitHubPRState, Fin 101, Nat) = do
    (lim, pg) <- bitraverse parseLim parsePg (pageLimit, page)
    filter <- case stateFilter of
                   "none"   => Just Nothing
                   "open"   => Just (Just Open)
                   "closed" => Just (Just Closed)
                   _        => Nothing -- <- error case
    pure (filter, lim, pg)
  in  whenJust args $ \(filter, lim, pg) => do
        pullsJsonStr <- listPullRequestsJsonStr config.org config.repo filter lim {page=pg}
        putStr pullsJsonStr
  where
    parseLim : String -> Maybe (Fin 101)
    parseLim = (\x => natToFin x 101) <=< parsePositive

    parsePg  : String -> Maybe Nat
    parsePg = parsePositive
handleAuthenticatedArgs @{config} ["user", "--json", username] =
  print $ json !(getUser username)
handleAuthenticatedArgs @{config} ["teamMembers", "--json", teamSlug] = do
  members <- forceListTeamMembers config.org teamSlug
  print . JArray $ JString <$> members

-- user-facing commands:
handleAuthenticatedArgs ["whoami"] = do
  jira <- liftIO configureJira
  Commands.whoami jira
handleAuthenticatedArgs ("whoami" :: _ :: _) =
  reject "The whoami command does not take any arguments."
handleAuthenticatedArgs ["sync"] =
  Commands.sync
handleAuthenticatedArgs ("sync" :: _ :: _) =
  reject "The sync command does not take any arguments."
handleAuthenticatedArgs ["branch"] =
  Commands.branch
handleAuthenticatedArgs ("branch" :: _ :: _) =
  reject "The branch command does not take any arguments."
handleAuthenticatedArgs ("quick" :: args) = do
  jira <- liftIO configureJira
  Commands.quick jira (parseQuickArgs args)
handleAuthenticatedArgs ("health" :: _ :: _) =
  reject "The health command does not take any arguments."
handleAuthenticatedArgs ["health"] =
  Commands.health
handleAuthenticatedArgs ("pr" :: args) = do
  jira <- liftIO configureJira
  case (parsePrArgs args) of
       Right args => Commands.pr jira args
       Left err   => exitError err
handleAuthenticatedArgs ["reflect"] =
  Commands.reflect
handleAuthenticatedArgs ("contribute" :: args) =
  case (parseContributeArgs args) of
       Right args => Commands.contribute args
       Left err   => exitError err
handleAuthenticatedArgs ["list"] =
  Commands.listOrgTeams
handleAuthenticatedArgs @{config} ["list", teamName] =
  Commands.list teamName
handleAuthenticatedArgs @{config} ("graph" :: args) =
  case (parseGraphArgs args) of
       Right args => Commands.graph args
       Left err   => exitError err
handleAuthenticatedArgs ("rq" :: "--dry" :: requestRest) = do
  jira <- liftIO configureJira
  Commands.request jira requestRest {dry=True}
handleAuthenticatedArgs ("request" :: "--dry" :: requestRest) = do
  jira <- liftIO configureJira
  Commands.request jira requestRest {dry=True}
handleAuthenticatedArgs ("rq" :: requestRest) = do
  jira <- liftIO configureJira
  Commands.request jira requestRest
handleAuthenticatedArgs ("request" :: requestRest) = do
  jira <- liftIO configureJira
  Commands.request jira requestRest
handleAuthenticatedArgs ("slow" :: args) =
  case (parseSlowArgs args) of
       Right args => Commands.slow args
       Left err   => exitError err
handleAuthenticatedArgs ["label"] =
  reject "The label command expects one or more labels as arguments."
handleAuthenticatedArgs ("label" :: label1 :: labels) = do
  jira <- liftIO configureJira
  Commands.label jira (label1 :: labels)

-- error case:
handleAuthenticatedArgs args =
  reject "Unexpected command line arguments: \{show args}."

||| There are a couple of reasons to skip config sync.
||| 1. We are about to run the sync command which is going to sync config
|||    explicity.
||| 2. We are about to run an internal command needed by config syncing
|||    so running config syncing before that command creates an infinite loop.
skipSyncForCommand : (args : List String) -> Bool
skipSyncForCommand ("sync" :: _) = True
skipSyncForCommand ["teamMembers", "--json", teamSlug] = True
skipSyncForCommand _ = False

||| Handle commands that only require configuration, or else
||| enforce authentication and handle commands that require auth.
handleConfiguredArgs : Config =>
                       (envGithubPAT : Maybe String)
                    -> List String
                    -> Promise' ()
handleConfiguredArgs @{config} _ ["config"] =
  printConfig
handleConfiguredArgs _ ["config", prop] =
  do value <- getConfig prop
     putStrLn value
handleConfiguredArgs _ ["config", prop, value] =
  ignore $ setConfig prop value

handleConfiguredArgs @{config} envPAT args = do
   -- Personal access token either comes from ENV or from config.
   Just pat <- pure $ envPAT <|> expose <$> config.githubPAT
     | Nothing => reject $ "Either the GITHUB_PAT or GH_TOKEN environment variable or githubPAT config "
                        ++ "property must be set to a personal access token."
   _ <- liftIO $ octokit pat config.apiBaseUrl

   config' <- if skipSyncForCommand args
                 then pure config
                 else syncIfOld config

   -- then handle any arguments given
   handleAuthenticatedArgs @{config'} args

skipConfigEchoForCommand : (args : List String) -> Bool
skipConfigEchoForCommand ["config"] = True 
                        -- ^ only if no additional args specified (those would
                        -- result in the full config not being printed by the
                        -- config command)
skipConfigEchoForCommand ("sync" :: _) = True
skipConfigEchoForCommand _ = False

-- bash and zsh completion are special cases where we don't want to create the config
-- if it doesn't exist yet so we handle it up front before loading config and then
-- handling any other input.
covering
handleArgs : (verbosity : VerbosityLevel)
          -> (envGithubPAT : Maybe String)
          -> (ttyStdout : Bool)
          -> (terminalColors : Bool)
          -> (terminalColumns : Nat)
          -> (editor : Maybe String)
          -> List String 
          -> IO ()
handleArgs _ envPAT _ _ _ _ ["--bash-completion", subcommand, curWord, prevWord] = shellCompletion envPAT Cmd subcommand curWord prevWord
handleArgs _ envPAT _ _ _ _ ["--zsh-completion", subcommand, curWord, prevWord] = shellCompletion envPAT CmdAndDescription subcommand curWord prevWord
handleArgs _ _      _ _ _ _ ["--bash-completion-script"] = putStrLn Bash.script
handleArgs _ _      _ _ _ _ ["--zsh-completion-script"] = putStrLn Zsh.script
handleArgs v envPAT ttyStdout terminalColors terminalColumns editor args =
  resolve'' $
    do -- create the config file before continuing if it does not exist yet
       let echo = not (skipConfigEchoForCommand args)
       config <- loadOrCreateConfig v envPAT ttyStdout terminalColors terminalColumns editor echo
       handleConfiguredArgs envPAT args

shouldUseColors : HasIO io => (ttyStdout : Bool) -> io Bool
shouldUseColors tty = do
  noColors <- getEnv "NO_COLOR"
  pure (isNothing noColors && tty)

data GlobalArg = VerboseArg

extractGlobalArgs : List String -> (List GlobalArg, List String)
extractGlobalArgs [] = ([], [])
extractGlobalArgs ("--verbose" :: xs) = mapFst (VerboseArg ::) (extractGlobalArgs xs)
extractGlobalArgs ("-v"        :: xs) = mapFst (VerboseArg ::) (extractGlobalArgs xs)
extractGlobalArgs (x :: xs) = mapSnd (x ::) (extractGlobalArgs xs)

S : VerbosityLevel -> VerbosityLevel
S (Verbosity k) = Verbosity (S k)

verbosityLevel : List GlobalArg -> VerbosityLevel
verbosityLevel [] = normal
verbosityLevel (VerboseArg :: xs) = S (verbosityLevel xs)

echoVerbosity : HasIO io => VerbosityLevel -> io ()
echoVerbosity v = do
  log v verbose "Verbosity levels that will be logged:"
  traverse_ (uncurry echoV) [ (normal ** %search)
                            , (verbose ** %search)
                            , (tedious ** %search)
                            ]
  where
    echoV : (v : VerbosityLevel) -> NotNone v -> io ()
    echoV x _ = do
      log v tedious "Considering \{show x} verbosity level..."
      log v x (show x)

covering
main : IO ()
main = do
  -- drop 1 for `harmony.js`
  strArgs <- drop 1 <$> getArgs
  let (args, strArgs) = extractGlobalArgs strArgs
  let verbosity = verbosityLevel args

  tty <- isTTY stdout
  terminalColors <- shouldUseColors tty
  terminalColumns <- maybe maximumLayoutWidth id <$> termCols
  editor <- getEnv "EDITOR"
  log verbosity tedious """
                        Running with:
                        - TTY: \{show tty}
                        - Color output: \{show terminalColors}
                        - Columns: \{show terminalColumns}
                        - EDITOR: \{show editor}
                        """
  -- short circuit for help, version commands
  case strArgs of
       []         => putStrLn (help terminalColors False terminalColumns)
       ["--help"] => putStrLn (help terminalColors True terminalColumns)
       ["help"]   => putStrLn (help terminalColors True terminalColumns)
       ("help" :: args') => 
         let command = fromMaybe "" $ head' args'
         in  case (subcommandHelp terminalColors terminalColumns command) of
                  (Just s) => putStrLn s
                  Nothing  => exitError "Unknown subcommand: \{command}"
       ["--version"] => printVersion True
       ["version"]   => printVersion True
       ["version", "-s"]      => printVersion False
       ["version", "--short"] => printVersion False
       ["verbosity"] => echoVerbosity verbosity
       _ => do
         envPAT <- pure $ !(getEnv "GITHUB_PAT") <|> !(getEnv "GH_TOKEN")
         handleArgs verbosity envPAT tty terminalColors terminalColumns editor strArgs
  -- Don't do anything after the case statement. A quirk of Promise is that
  -- anything after the case will be run before promises from `handleArgs`
  -- complete most likely.

