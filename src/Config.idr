module Config

import AppVersion
import Data.Config
import Data.Either
import Data.GHIssue
import Data.List
import Data.List.PrefixSuffix
import Data.List1
import Data.Project
import Data.Promise
import Data.String
import Data.Team
import Data.Theme
import Data.User
import Data.VerbosityLevel
import Decidable.Equality
import FFI.Concurrency
import FFI.GitHub
import JSON.Parser
import System
import System.File
import System.Git

import Language.JSON.Accessors
import Util
import Util.String
import Util.Prompting
import Util.Log

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Util
import Text.PrettyPrint.Prettyprinter.Render.Terminal

import Language.Reflection
import Derive.Prelude

%language ElabReflection

%default total

writeConfig : Config -> Promise' Config
writeConfig config =
  do res <- writeFile config.filepath (show $ json config)
     case res of
          Right () => pure config
          Left err => reject "Failed to write updated config file to \{config.filepath}: \{show err}."

||| Create a fork of this program that retrieves users for the given team
||| and outputs the result as JSON.
forkedTeamMembers : VerbosityLevel -> (teamSlug : String) -> Promise' Future
forkedTeamMembers verbosity teamSlug = fork verbosity "teamMembers --json \{teamSlug}"

||| List members of all of the given teams.
|||
||| Each teams' membership is fetched concurrently. If the current "org" is
||| actually an individual GitHub user, this fails. Only call this in the
||| context of an org.
forceListTeamsMembers : VerbosityLevel -> (teamSlugs : List String) -> Promise' (List String)
forceListTeamsMembers verbosity teamSlugs = do
  memberJsons <- promiseAll =<< traverse (forkedTeamMembers verbosity) teamSlugs
  members <- either $ traverse (array string) memberJsons
  pure $ join members

UserSlug : Type
UserSlug = String

TeamSlug : Type
TeamSlug = String

||| For non-orgs, provide a fallback
nonOrgFallback : (Lazy a) -> Promise OrgError a -> Promise String a
nonOrgFallback x p = bindError p (\case NotAnOrg => pure x; Msg err => reject err)

||| Either get the full organization teams and members lists or get the
||| combined members of teams being filtered to depending on the first
||| argument.
orgOrFilteredTeamsAndMembers : Octokit =>
                               VerbosityLevel
                            -> (org : String)
                            -> (filterToTeams : Bool)
                            -> (currentTeams : List String)
                            -> Promise' (List UserSlug, List TeamSlug)
orgOrFilteredTeamsAndMembers verbosity org filterToTeams currentTeams =
  if filterToTeams
     then do
       teamMembers <- forceListTeamsMembers verbosity currentTeams
       pure (teamMembers, currentTeams)
     else do
       teamSlugs  <- nonOrgFallback [] $ listTeamNames org
       orgMembers <- nonOrgFallback [] $ listOrgMembers org 100
       pure (orgMembers, teamSlugs)

export
syncConfig : Config => Octokit => (echo : Bool) -> Promise' Config
syncConfig @{config} echo = do
  log verbose "Getting users and teams..."
  (orgMembers, teamSlugs) <-
    orgOrFilteredTeamsAndMembers config.verbosity config.org config.handPickedTeams config.teamSlugs
  log verbose "Getting repository labels..."
  labelNames <- listRepoLabels config.org config.repo
  log verbose "Getting repository projects..."
  repoProjects <- map reference <$> listRepoProjects config.org config.repo
  log verbose "Getting authenticated username..."
  githubUser <- login <$> getSelf
  updatedAt  <- cast {to=Data.Config.Timestamp} <$> time
  let config' = { updatedAt    := updatedAt
                , teamSlugs    := teamSlugs
                , repoLabels   := labelNames
                , repoProjects := repoProjects
                , orgMembers   := orgMembers
                , githubUser   := Just githubUser
                } config
  log @{config} verbose "Writing config..."
  ignore $ writeConfig config'
  when echo $ do
    log @{config} normal "Your updated configuration is:"
    log @{config} normal $ show config'
  pure config'

export
syncIfOld : Octokit => Config -> Promise' Config
syncIfOld config =
  if config.updatedAt < !oneDayAgo
     then syncConfig False
     else pure config
  where
    oneDayAgo : HasIO io => io Data.Config.Timestamp
    oneDayAgo =
      do let oneDay = 86_400
         now <- time
         pure $ cast (now - oneDay)

||| Add the given PR numbers to the list of ignored PRs in the
||| config file. This results in a write to the config file and
||| also returns the updated config.
export
addIgnoredPRs : Config -> List Integer -> Promise' Config
addIgnoredPRs config is =
  writeConfig $
    { ignoredPRs := (nub $ config.ignoredPRs ++ is) } config

export
setDefaultParentIssue : Config -> GHIssueRef -> Promise' Config
setDefaultParentIssue config issue =
  -- TODO: swap out `id` for an update of the jira case
  let config' = updateIssueConfig config { defaultParentIssue := Just issue.number } id
  in  writeConfig config'

export
clearDefaultParentIssue : Config -> Promise' Config
clearDefaultParentIssue config =
  let config' = updateIssueConfig config { defaultParentIssue := Nothing } { defaultParentIssue := Nothing }
  in  writeConfig config'

||| Determine if any configuration settings are inconsistent with each other or result in
||| behavior that is likely undesirable.
checkConfigConsistency : Config -> Either (Doc AnsiStyle) ()
checkConfigConsistency config = do
  checkRequestSettings config
  checkIssueSettings config
  where
    checkRequestSettings : Config -> Either (Doc AnsiStyle) ()
    checkRequestSettings config =
      if not (config.requestTeams || config.requestUsers)
         then Left $ (annotate (color Yellow) . hsep $ [
                "`requestUsers` and `requestTeams` are both False."
              , reflow "This means `harmony request` commands will only ever request reviews from users that are specified with the `+<userlogin>` syntax."
              , reflow "More commonly, you want Harmony to at least request review for either a team or a user from a team when you say `harmony request teamname`;"
              , reflow "It's suggested to either `harmony config requestUsers true` or `harmony config requestTeams true` (or both)."
              ]) <+> hardline
         else Right ()

    checkIssueSettings : Config -> Either (Doc AnsiStyle) ()
    checkIssueSettings config =
      let jiraWithGithub = config.issuePreference == Jira && config.branchParsing == Github
          githubWithJira = config.issuePreference == Github && config.branchParsing == Jira
      in if jiraWithGithub || githubWithJira
         then Left $ (annotate (color Yellow) . hsep $ [
                reflow "`issuePreference` is \{show config.issuePreference} and `branchParsing` is \{show config.branchParsing}."
              , reflow "This means harmony will create issues with one platform but only ever parse issue references in the other."
              , reflow "Perhaps branch parsing of `both` would be preferable."
              ]) <+> hardline
         else Right ()

record GitRemote where
  constructor Remote
  domain, org, repo : String

%runElab derive `{GitRemote} [Eq, Show]

dropPrefix' : (prefx : String) -> String -> Maybe String
dropPrefix' prefx = map pack . drop' . unpack
  where
    drop' : List Char -> Maybe (List Char)
    drop' xs with (dropPrefix (unpack prefx) xs)
      drop' xs | (Yes (suffix ** _)) = Just suffix
      drop' xs | (No contra)         = Nothing

parseGitHubURI : String -> Maybe GitRemote
parseGitHubURI str = parseHTTPS str <|> parseSSH str
  where
    parseHTTPSDomain : String -> Maybe (String, String)
    parseHTTPSDomain uri =
      let (domain ::: rest@(_ :: _)) = split (== '/') uri
            | _ => Nothing
      in  Just (domain, join "/" rest)

    parseSSHDomain : String -> Maybe (String, String)
    parseSSHDomain uri =
      let (domain ::: rest@(_ :: _)) = split (== ':') uri
            | _ => Nothing
      in  Just (domain, join ":" rest)

    parseUri : (domain : String) -> (suffix : String) -> Maybe GitRemote
    parseUri domain suffix = do
      let (orgAndRepo, _) = break (== '.') suffix
      (org ::: repo :: []) <- pure $ split (== '/') orgAndRepo
        | _ => Nothing
      pure $ Remote domain org repo

    parseHTTPS : String -> Maybe GitRemote
    parseHTTPS = dropPrefix' "https://" >=> parseHTTPSDomain >=> uncurry parseUri

    parseSSH : String -> Maybe GitRemote
    parseSSH = dropPrefix' "git@" >=> parseSSHDomain >=> uncurry parseUri

update : Functor f => (String -> f a) -> (a -> b -> b) -> b -> String -> f b
update f g c = map (flip g c) . f

defaultParser : SettableProp n h -> (String -> Maybe (Maybe a)) -> String -> Maybe (Maybe a)
defaultParser p f str =
  let (h ** prop) = reifyProp' p
  in
  if propIsOptional prop
     then case (toLower str) of
               "none" =>  Just Nothing
               str => f str
     else f str

defaultUpdate : SettableProp n h -> (String -> Maybe (Maybe a)) -> (Maybe a -> b -> b) -> b -> String -> Maybe b
defaultUpdate p parser g =
  update (defaultParser p parser) g

propSetter : SettableProp n h -> (Config -> String -> Maybe Config)
propSetter p@RequestTeams         = update parseBool (\b => { requestTeams := b })
propSetter p@RequestUsers         = update parseBool (\b => { requestUsers := b })
propSetter p@BugfixPRTitlePrefix  = defaultUpdate p (Just . Just) (\s => { bugfixPRTitlePrefix := s })
propSetter p@AddPrTreeDescription = update parseBool (\b => { addPrTreeDescription := b })
propSetter p@DefaultRemote        = update Just (\s => { defaultRemote := s })
propSetter p@MainBranch           = update Just (\s => { mainBranch := s })
propSetter p@ThemeProp            = update parseString (\t => { theme := t })
propSetter p@GithubPAT            = defaultUpdate p (Just . Just) (\s => { githubPAT := hide <$> s })
propSetter p@JiraPAT              = defaultUpdate p (Just . Just) (\s => { jiraPAT := hide <$> s })
propSetter p@JiraUser             = defaultUpdate p (Just . Just) (\s => { jiraUser := s })
propSetter p@JiraDomain           = defaultUpdate p (Just . Just) (\s => { jiraDomain := s })
propSetter p@CommentOnRequest     =
  update (parseCommentConfig . toLower) (\b => { commentOnRequest := b })
propSetter p@ParseBranchStrategy  =
  update (parseBranchConfig . toLower) (\s => { branchParsing := s })
propSetter p@IssuePreference  =
  update (parseIssuePlatform . toLower) (\s => { issuePreference := s, issueConfig := empty })
propSetter p@SlugTitlePosition  =
  update (parseTitleSlugPosition . toLower) (\s => { titleSlugPosition := s })
propSetter p@DefaultProject       =
  \config,str =>
    updateIssueConfig' config 
     (\issueConfig => 
           let parse = defaultParser p (map Just . projectByNumber config.repoProjects <=< parsePositive)
               project = parse str
           in  (\pr => { defaultProject := pr } issueConfig) <$> project
     )
     (\issueConfig => 
           let parse = defaultParser p (Just . Just)
               project = parse str
           in  (\pr => { defaultProject := pr } issueConfig) <$> project
     )
    where
      projectByNumber : List ProjectRef -> Nat -> Maybe ProjectRef
      projectByNumber xs n = find (\p => p.number == cast n) xs
propSetter p@DefaultParentIssue   =
  \config,str =>
    updateIssueConfig' config 
     (\issueConfig => 
           let parse = defaultParser p (map Just . parsePositive)
               parentIssue = parse str
           in  (\pi => { defaultParentIssue := pi } issueConfig) <$> parentIssue
     )
     (\issueConfig => 
           let parse = defaultParser p (Just . Just)
               parentIssue = parse str
           in  (\pi => { defaultParentIssue := pi } issueConfig) <$> parentIssue
     )

||| Attempt to set a property and value given String representations.
||| After setting, write the config and return the updated result.
export
setConfig : Config =>
            (prop : String)
         -> (value : String)
         -> Promise' Config
setConfig @{config} prop value with (settablePropNamed prop)
  _ | Nothing = reject "\{prop} cannot be set via `config` command."
  _ | Just (Evidence _ p) with ((propSetter p) config value)
    _ | Nothing = reject "\{value} is not a valid value for \{prop}."
    _ | Just config' = do either (renderIO @{config'}) pure (checkConfigConsistency config')
                          writeConfig config'

propGetter : SettableProp n h -> (Config -> String)
propGetter RequestTeams         = show . requestTeams
propGetter RequestUsers         = show . requestUsers
propGetter CommentOnRequest     = show . commentOnRequest
propGetter ParseBranchStrategy  = show . branchParsing
propGetter IssuePreference      = show . issuePreference
propGetter SlugTitlePosition    = show . titleSlugPosition
propGetter BugfixPRTitlePrefix  = show . bugfixPRTitlePrefix
propGetter AddPrTreeDescription = show . addPrTreeDescription
propGetter DefaultRemote        = show . defaultRemote
propGetter MainBranch           = show . mainBranch
propGetter DefaultProject       = (\c => showDefaultProject c.issueConfig)
propGetter DefaultParentIssue   = (\c => showDefaultParentIssue c.issueConfig)
propGetter ThemeProp            = show . theme
propGetter GithubPAT            = maybe "Not set (will use $GITHUB_PAT or $GH_TOKEN environment variable)" show . githubPAT
propGetter JiraPAT              = maybe "Not required and not set (will use $JIRA_API_TOKEN or $ATLASSIAN_API_TOKEN environment variable)" show . jiraPAT
propGetter JiraUser             = maybe "Not set" show . jiraUser
propGetter JiraDomain           = maybe "Not set" show . jiraDomain

export
getConfig : Config =>
            (prop : String)
         -> Promise' String
getConfig @{config} prop with (settablePropNamed prop)
  getConfig @{config} prop | Nothing = reject "\{prop} cannot get read via `config` command."
  getConfig @{config} prop | (Just (Evidence _ p)) = pure $ (propGetter p) config

export
settablePropsWithHelp : Config => Doc AnsiStyle
settablePropsWithHelp = vsep $ help <$> settablePropNamesAndHelp
  where
    help : (String, Doc AnsiStyle) -> Doc AnsiStyle
    help (n, h) =
      let padding : Int := cast $ longestSettablePropName `minus` (length n)
      in  (annotate (color Green) $ pretty n) <+> pretty ":" <++> indent padding h

||| Look for "origin" in a list of remote names or else
||| fallback to the first name.
preferOriginRemote : List String -> String
preferOriginRemote names =
  case find (== "origin") names of
       Just n  => n
       Nothing => fromMaybe "origin" (head' names)

||| Get the user's selection of any number of teams from the given list.
||| The user should have already been presented with the list of teams to
||| choose from and prompted to choose from them. 
|||
||| Entries can be either team names or indices into the list of teams.
||| Index (numeric) entries by the user should be 1-indexed.
||| A blank line ends selection.
getSelectTeams : HasIO io => (fuel : Fuel) -> (allTeams : List Team) -> io (List Team)
getSelectTeams Dry _ = pure []
getSelectTeams (More fuel) allTeams = trim <$> getLine >>= go
  where
    go : (line : String) -> io (List Team)
    go "" = pure []
    go line =
      case parsePositive {a=Nat} line of
           Just 0   => do printWarning "Indices are 1 or greater. Please choose again."
                          getSelectTeams fuel allTeams
           Just idx => case inBounds (idx `minus` 1) allTeams of
                            Yes _ => pure $ index (idx `minus` 1) allTeams :: !(getSelectTeams fuel allTeams)
                            No  _ => do printWarning "\{show idx} is not in bounds. Please choose again."
                                        getSelectTeams fuel allTeams
           Nothing  => case find ((==) line . name) allTeams of
                            Just team => pure $ team :: !(getSelectTeams fuel allTeams)
                            Nothing   => do printWarning "\{line} is not an available team name. Please choose again."
                                            getSelectTeams fuel allTeams

createConfig : (verbosity : VerbosityLevel)
            -> (envGithubPAT : Maybe String)
            -> (ttyStdout : Bool)
            -> (terminalColors : Bool)
            -> (terminalColumns : Nat)
            -> (editor : Maybe String)
            -> (echo : Bool)
            -> Promise' Config
createConfig verbosity envGithubPAT ttyStdout terminalColors terminalColumns editor echo = do
  log verbosity
      normal """
             Creating a new configuration (storing in \{Config.filename})..."

             """

  let defaultPATString = enterForDefaultStr "unset"
  putStr $ unlines [ "Harmony uses a GitHub Personal Access Token (PAT) to communicate with GitHub."
                   , "You can set this via the $GITHUB_PAT or $GH_TOKEN environment variables or a config property."
                   , "If you don't set in your config now, you can set later with `harmony config githubPAT abcdefg`."
                   , "The ENV var will always take precedence over the config property."
                   , ""
                   , "What PAT would you like to set in the config file?\{defaultPATString}"
                   ]
  configPAT <- (\case "" => Nothing; s => Just s) . trim <$> getLine

  -- Personal access token either comes from the ENV or the config property
  Just pat <- pure $ envGithubPAT <|> configPAT
    | _ => reject $ "Either the GITHUB_PAT or GH_TOKEN environment variables or githubPAT config "
                 ++ "property must be set to a personal access token."

  remoteGuess <- preferOriginRemote <$> listRemotes
  defaultDomainOrgAndRepo <- (parseGitHubURI <$> remoteURI remoteGuess) <|> pure Nothing

  putStrLn ""
  domain <-
    getLineEnterForDefault
      "What GitHub domain would you like to use harmony for?"
      (domain defaultDomainOrgAndRepo)

  putStrLn ""
  org <-
    getLineEnterForDefault
      "What GitHub org would you like to use harmony for?"
      (org defaultDomainOrgAndRepo)

  putStrLn ""
  repo <-
    getLineEnterForDefault 
      "What repository would you like to use harmony for?"
      (repo defaultDomainOrgAndRepo)

  putStrLn ""
  defaultRemote <-
    getLineEnterForDefault
      "What GitHub remote repo would you like to use harmony for?"
      (Just remoteGuess)

  putStrLn ""
  branchParsing <- branchParsingPrompt

  _ <- liftIO $ octokit pat (apiBaseUrl domain)
  teamDetails <- nonOrgFallback [] $ listTeamsDetailed org

  prRequestBehavior <- prRequestPrompts teamDetails
  let (requestTeams, requestUsers) = (shouldRequestTeams prRequestBehavior, shouldRequestUser prRequestBehavior)

  -- If the user wants to defer requesting review to GitHub then there's no
  -- benefit to configuring the comment behavior used when harmony requests
  -- a review.
  commentOnRequest <-
    if shouldDeferRequestToGitHub prRequestBehavior
       then pure None
       else do 
         putStrLn ""
         commentConfigPrompt 

  (handPickedTeams, teamSlugs) <- teamFilterPrompt org teamDetails

  putStrLn ""
  theme <- themePrompt

  log verbosity
      normal """

             Creating config...
             """
  updatedAt  <- cast <$> time
  log verbosity verbose "Determining repository main branch..."
  mainBranch <- getRepoDefaultBranch org repo
  let ephemeral = MkEphem {
      filepath = "./\{Config.filename}"
    , ttyStdout
    , colors   = terminalColors
    , columns  = terminalColumns
    , editor
    , verbosity
    }
  let githubPAT = hide <$> configPAT
  -- write just auth stuff to the config file before getting users/teams (that
  -- code can spin up additional processes that may read auth for github)
  log verbosity verbose "Writing temporary config..."
  writeAuthOnlyConfig updatedAt domain org repo githubPAT ephemeral
  log verbosity verbose "Getting users and teams..."
  (orgMembers, teamSlugs) <-
      orgOrFilteredTeamsAndMembers verbosity org handPickedTeams teamSlugs
  log verbosity verbose "Getting repository labels..."
  repoLabels   <- listRepoLabels org repo
  log verbosity verbose "Getting repository projects..."
  repoProjects <- map reference <$> listRepoProjects org repo
  log verbosity verbose "Getting authenticated username..."
  githubUser   <- login <$> getSelf
  let addPrTreeDescription = False
  let bugfixPRTitlePrefix = Nothing
  let defaultProject = Nothing
  let defaultParentIssue = Nothing
  let ignoredPRs = []
  let githubUser = Just githubUser
  let titleSlugPosition = Prefix
  let issuePreference = Github
  let issueConfig = empty
  let jiraPAT = Nothing
  let jiraUser = Nothing
  let jiraDomain = Nothing
  let writeOnly = MkWriteOnly appVersion
  let config = MkConfig {
      updatedAt
    , domain
    , org
    , repo
    , defaultRemote
    , mainBranch
    , requestTeams
    , requestUsers
    , commentOnRequest
    , branchParsing
    , issuePreference
    , issueConfig
    , titleSlugPosition
    , bugfixPRTitlePrefix
    , addPrTreeDescription
    , handPickedTeams
    , teamSlugs
    , repoLabels
    , repoProjects
    , orgMembers
    , ignoredPRs
    , githubPAT
    , githubUser
    , jiraPAT
    , jiraUser
    , jiraDomain
    , theme
    , ephemeral
    , writeOnly
    }
  log verbose "Writing permanent config..."
  ignore $ writeConfig config
  when echo $ do
    log normal "Your new configuration is:"
    log normal $ show config
    either renderIO pure (checkConfigConsistency config)
    -- ^ I'm on the fence about whether this warning should be logged at the
    --   normal level or always output (i.e. are warnings their own thing?)
    log normal "-----"
  pure config

  where
    domain : Maybe GitRemote -> Maybe String
    domain = map (.domain)

    org : Maybe GitRemote -> Maybe String
    org = map (.org)

    repo : Maybe GitRemote -> Maybe String
    repo = map (.repo)

    writeAuthOnlyConfig : Config.Timestamp -> String -> String -> String -> Maybe (Hidden String) -> Ephemeral -> Promise' ()
    writeAuthOnlyConfig updatedAt domain org repo githubPAT ephemeral =
      ignore . writeConfig $
        { updatedAt := updatedAt
        , domain    := domain
        , org       := org
        , repo      := repo
        , githubPAT := githubPAT
        , ephemeral := ephemeral } simpleDefaults

    defaultStr : (GitRemote -> String) -> Maybe GitRemote -> String
    defaultStr f = fromMaybe "" . map (enterForDefaultStr . f)

    commentConfigPrompt : HasIO io => io CommentStrategy
    commentConfigPrompt = do
      let defaultStr = enterForDefaultStr "name" 
      putStrLn "What kind of comment would you like Harmony to leave when it requests reviewers? [none/name/at-mention]\{defaultStr}"
      offerRetry "The comment strategy must be 'none', 'name', or 'at-mention'. Which would you prefer?" 
                 "Could not parse the input as a valid option; will use 'name' for now."
                 Name $
                   parseCommentConfig . orIfEmpty (Just "name") . trim <$> getLine

    themePrompt : HasIO io => io Theme
    themePrompt = do
      let defaultStr = enterForDefaultStr "dark"
      putStrLn "Would you like harmony configured for a 'dark' or 'light' terminal background?\{defaultStr}"
      offerRetry "The theme must be either 'dark' or 'light'. Which would you prefer?" 
                 "Could not parse the input as a valid theme; will use 'dark' for now."
                 Dark $
                   Theme.parseString . orIfEmpty (Just "dark") . trim <$> getLine

    branchParsingPrompt : HasIO io => io ParseBranchStrategy
    branchParsingPrompt = do
      let defaultStr = enterForDefaultStr "none"
      putStrLn "Would you like harmony to parse branch names for 'jira' slugs or 'github' issue numbers to use as part of new PR title or body?\{defaultStr}"
      offerRetry "Branch parsing must be 'none', 'jira', or 'github'. Which would you prefer?" 
                 "Could not parse the input as a valid option; will use 'none' for now."
                 None $
                   parseBranchConfig . orIfEmpty (Just "none") . trim <$> getLine

    teamFilterPrompt : HasIO io => (org : String) -> (allTeams : List Team) -> io (Bool, List TeamSlug)
    teamFilterPrompt org allTeams = 
      let numTeams = length allTeams
      in  if numTeams < 3
             then pure (False, slug <$> allTeams)
             else do
               putStrLn ""
               putStrLn "The \{org} org has \{show numTeams} teams."
               putStrLn "It is recommended to configure harmony for a subset of teams if you won't be working with all of them."
               putStrLn ""                                                                         
               True <- yesNoPrompt "Would you like to configure harmony for a subset of teams?"
                 | False => pure (False, slug <$> allTeams)
               putStrLn ""
               putStrLn "The teams available are:"
               traverse_ (putStrLn . \(idx, t) => "\{show idx} \{t.name}") (zip [1..(numTeams + 1)] allTeams)
               putStrLn ""
               putStrLn "Enter team names or indexes to filter to below, one per line. A blank line ends selection."
               filteredTeams <- map slug <$> getSelectTeams (limit (numTeams + 5)) allTeams
               --                                                       ^
               --  Arbitrarily give the user 5 extra attempts in case they
               --  choose out of bounds indices or have typos in team names.
               --  They won't be selecting all teams anyway.
               pure (True, filteredTeams)

    data PrRequestBehavior = DeferToGithub
                           | TeamsAndUser (Bool, Bool)

    shouldRequestTeams : PrRequestBehavior -> Bool
    shouldRequestTeams DeferToGithub = True
    shouldRequestTeams (TeamsAndUser (teams, _)) = teams
    
    shouldRequestUser : PrRequestBehavior -> Bool
    shouldRequestUser DeferToGithub = False
    shouldRequestUser (TeamsAndUser (_, users)) = users

    shouldDeferRequestToGitHub : PrRequestBehavior -> Bool
    shouldDeferRequestToGitHub DeferToGithub = True
    shouldDeferRequestToGitHub (TeamsAndUser _) = False

    ||| Ask whether to request users and request teams when picking a team from
    ||| harmony.
    prRequestPrompts : HasIO io => (teamDetails : List Team) -> io PrRequestBehavior
    prRequestPrompts teams = 
      case filter reviewDelegationEnabled teams of
           []    => TeamsAndUser <$> promptEach
           teams' => do
             putStrLn ""
             putStrLn "The following teams are configured for automatic GitHub review requests:"
             printAutoReviewRequestSummaries teams'
             putStrLn ""
             False <- yesNoPrompt "Would you like harmony to defer to GitHub for automatically picking peer reviewers?"
               | True => pure DeferToGithub
             TeamsAndUser <$> promptEach

    where
      promptEach : io (Bool, Bool)
      promptEach = do
        putStrLn ""
        requestTeams <-
          yesNoPrompt "Would you like harmony to request reviews from teams when it requests reviewers?"

        putStrLn ""
        requestUsers <-
          yesNoPrompt "Would you like harmony to request reviews from individual users when it requests a teams review?"

        pure (requestTeams, requestUsers)

      printAutoReviewRequestSummaries : List Team -> io ()
      printAutoReviewRequestSummaries teams =
        for_ teams $ \team =>
          putStrLn "\{team.name}: \{show team.reviewRequestDelegation}"

data ConfigError = File FileError
                 | Parse String

Show ConfigError where
  show (File e)  = show e
  show (Parse e) = show e

findConfig : HasIO io => (startDir : String) -> Fuel -> io (Maybe String)
findConfig startDir Dry = pure Nothing
findConfig startDir (More fuel) = 
  let location = "\{startDir}/\{Config.filename}"
  in if !(exists location)
       then pure (Just location)
       else findConfig "\{startDir}/.." fuel

export
covering
loadConfig : HasIO io => 
             (verbosity : VerbosityLevel)
          -> (ttyStdout : Bool)
          -> (terminalColors : Bool)
          -> (terminalColumns : Nat)
          -> (editor : Maybe String)
          -> io (Either ConfigError Config)
loadConfig v ttyStdout terminalColors terminalColumns editor = let (>>=) = (>>=) @{Monad.Compose} in
  do location   <- mapFst File . maybeToEither FileNotFound <$>
                     findConfig "." (limit 10)
     configFile <- mapFst File <$> 
                     readFile location
     pure . mapFst Parse $ parseConfig (MkEphem location ttyStdout terminalColors terminalColumns editor v) configFile

export
covering
loadOrCreateConfig : (verbosity : VerbosityLevel)
                  -> (envGithubPAT : Maybe String)
                  -> (ttyStdout : Bool)
                  -> (terminalColors : Bool)
                  -> (terminalColumns : Nat)
                  -> (editor : Maybe String)
                  -> (echoIfCreated : Bool)
                  -> Promise' Config
loadOrCreateConfig v envGithubPAT ttyStdout terminalColors terminalColumns editor echoIfCreated = do
  Right config <- loadConfig v ttyStdout terminalColors terminalColumns editor
    | Left (File FileNotFound) => createConfig v envGithubPAT ttyStdout terminalColors terminalColumns editor echoIfCreated
    | Left err => reject "Error loading \{Config.filename}: \{show err}."
  pure config

