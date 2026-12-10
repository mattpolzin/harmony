module Data.Config

import AppVersion
import Data.Either
import Data.GHIssue
import Data.List
import Data.List.Elem
import Data.Project
import Data.String
import Data.Theme
import Data.Vect
import Data.VerbosityLevel
import JSON.Parser
import Language.JSON.Accessors

import public Data.DPair

import Language.Reflection
import Util.Reflection

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Util
import Text.PrettyPrint.Prettyprinter.Render.Terminal

%language ElabReflection

%default total

||| Unix Timestamp (seconds since epoch).
public export
Timestamp : Type
Timestamp = Bits32

public export
record Ephemeral where
  constructor MkEphem
  ||| The file path where the current configuration should be persisted.
  filepath  : String
  ||| True if the stdout file is a TTY terminal.
  ttyStdout : Bool
  ||| True to use ANSI terminal colors.
  colors    : Bool
  ||| The number of columns available in the terminal (at launch).
  columns   : Nat
  ||| If set, a preferred editor to use for writing PR desriptions.
  editor    : Maybe String
  ||| Logging verbosity.
  verbosity : VerbosityLevel

public export
record WriteOnly where
  constructor MkWriteOnly
  ||| The current harmony version
  version : String

export
data Hidden a = Hide a

export
hide : a -> Hidden a
hide = Hide

export
expose : Hidden a -> a
expose (Hide x) = x

export
Show (Hidden a) where
  show _ = "xxxxxxxx (hidden)"

namespace CommentStrategy
  public export
  data CommentStrategy = None | Name | AtMention

  export
  Show CommentStrategy where
    show None = "none"
    show Name = "name"
    show AtMention = "at-mention"

  export
  parseCommentConfig : String -> Maybe CommentStrategy
  parseCommentConfig "none" = Just None
  parseCommentConfig "name" = Just Name
  parseCommentConfig "at-mention" = Just AtMention
  parseCommentConfig "atmention" = Just AtMention
  parseCommentConfig _ = Nothing

commentConfig : JSON -> Either String CommentStrategy
commentConfig = (map toLower . string)  >=> (maybeToEither "" . parseCommentConfig)
  where
    err : String
    err = "Expected the commentOnRequest setting to be 'none', 'name', or 'at-mention'"

namespace ParseBranchStrategy
  public export
  data ParseBranchStrategy = None | Jira | Github | Both

  export
  Show ParseBranchStrategy where
    show None   = "none"
    show Jira   = "jira"
    show Github = "github"
    show Both = "both"

  export
  Eq ParseBranchStrategy where
    None   == None   = True
    Jira   == Jira   = True
    Github == Github = True
    Both == Both = True
    _ == _ = False

  export
  parseBranchConfig : String -> Maybe ParseBranchStrategy
  parseBranchConfig "none"   = Just None
  parseBranchConfig "jira"   = Just Jira
  parseBranchConfig "github" = Just Github
  parseBranchConfig "both" = Just Both
  parseBranchConfig _ = Nothing

branchConfig : JSON -> Either String ParseBranchStrategy
branchConfig = (map toLower . string)  >=> (maybeToEither "" . parseBranchConfig)
  where
    err : String
    err = "Expected the branchParsing setting to be 'none', 'github', 'jira', or 'both'"

namespace IssuePlatform
  public export
  data IssuePlatform = Github | Jira

  export
  Show IssuePlatform where
    show Jira   = "jira"
    show Github = "github"

  export
  Eq IssuePlatform where
    Jira   == Jira   = True
    Github == Github = True
    _ == _ = False

  export
  parseIssuePlatform : String -> Maybe IssuePlatform
  parseIssuePlatform "jira"   = Just Jira
  parseIssuePlatform "github" = Just Github
  parseIssuePlatform _ = Nothing

issuePlatform : JSON -> Either String IssuePlatform
issuePlatform = (map toLower . string)  >=> (maybeToEither "" . parseIssuePlatform)
  where
    err : String
    err = "Expected the issuePlatform setting to be 'github'" -- , or 'jira'"

namespace TitleSlugPosition
  public export
  data TitleSlugPosition = Prefix | Suffix

  export
  Show TitleSlugPosition where
    show Prefix = "prefix"
    show Suffix = "suffix"

  export
  Eq TitleSlugPosition where
    Prefix == Prefix = True
    Suffix == Suffix = True
    _ == _ = False

  export
  parseTitleSlugPosition : String -> Maybe TitleSlugPosition
  parseTitleSlugPosition "prefix" = Just Prefix
  parseTitleSlugPosition "suffix" = Just Suffix
  parseTitleSlugPosition _ = Nothing

titleSlugConfig : JSON -> Either String TitleSlugPosition
titleSlugConfig = (map toLower . string)  >=> (maybeToEither "" . parseTitleSlugPosition)
  where
    err : String
    err = "Expected the titleSlugPosition setting to be 'prefix', or 'suffix'"

Alternative (Either String) where
  empty = Left "empty"

  (Right x) <|> _ = Right x
  (Left x) <|> b = b

public export
record IssueConfig projectTy issueIdTy where
  constructor MkIssueConfig
  ||| The project to add new issues to by default (if any).
  defaultProject     : Maybe projectTy
  ||| The parent issue number (GitHub) or slug (Jira) to add new issues to by
  ||| default (if any).
  defaultParentIssue : Maybe issueIdTy

public export
GithubIssueConfig : Type
GithubIssueConfig = IssueConfig ProjectRef Integer

public export
JiraIssueConfig : Type
JiraIssueConfig = IssueConfig String String

public export
data PlatformIssueConfig : IssuePlatform -> Type where
  JiraIssues : JiraIssueConfig -> PlatformIssueConfig Jira
  GithubIssues : GithubIssueConfig -> PlatformIssueConfig Github

export
showDefaultProject : PlatformIssueConfig i -> String
showDefaultProject (JiraIssues x) = maybe "Not set" show x.defaultProject
showDefaultProject (GithubIssues x) = maybe "Not set" show x.defaultProject

export
showDefaultParentIssue : PlatformIssueConfig i -> String
showDefaultParentIssue (JiraIssues x) = maybe "Not set" show x.defaultParentIssue
showDefaultParentIssue (GithubIssues x) = maybe "Not set" show x.defaultParentIssue

export
empty : {i : _} -> PlatformIssueConfig i
empty {i = Github} = GithubIssues (MkIssueConfig Nothing Nothing)
empty {i = Jira} = JiraIssues (MkIssueConfig Nothing Nothing)

export
ghIssueConfig : PlatformIssueConfig _ -> Maybe GithubIssueConfig
ghIssueConfig (GithubIssues x) = Just x
ghIssueConfig _ = Nothing

export
jiraIssueConfig : PlatformIssueConfig _ -> Maybe JiraIssueConfig
jiraIssueConfig (JiraIssues x) = Just x
jiraIssueConfig _ = Nothing

parsePlatformIssueConfig : (i : IssuePlatform) -> List (String, JSON) -> Either String (PlatformIssueConfig i)
parsePlatformIssueConfig i props =
  go (lookup "defaultProject" props) (lookup "defaultParentIssue" props)
  -- TODO 9.0.0: Make defaultProject and defaultParentIssue required part of
  -- config file (default to Nothing)

  where
    go : Maybe JSON -> Maybe JSON -> Either String (PlatformIssueConfig i)
    go maybeDefaultProject maybeDefaultParentIssue = 
      case i of
           Github => do
             dp <- maybe (Right Nothing) (optional parseProjectRef) maybeDefaultProject
             dpi <- maybe (Right Nothing) (optional integer) maybeDefaultParentIssue
             pure (GithubIssues (MkIssueConfig dp dpi))
           Jira => do
             dp <- maybe (Right Nothing) (optional string) maybeDefaultProject
             dpi <- maybe (Right Nothing) (optional string) maybeDefaultParentIssue
             pure (JiraIssues (MkIssueConfig dp dpi))

public export
record Config where
  constructor MkConfig
  ||| Timestamp when the config was last syncronized with GitHub.
  updatedAt     : Timestamp
  ||| The GitHub domain (most commonly github.com).
  domain        : String
  ||| The org or user the repository lives under.
  org           : String
  ||| The repository slug (not its name).
  repo          : String
  ||| The remote name (e.g. "origin")
  defaultRemote : String
  ||| The main branch. New PRs are based off of this branch.
  mainBranch    : String
  ||| True to request review from teams as well as individual users on PRs.
  requestTeams  : Bool
  ||| True to request review from users as well as teams on PRs.
  requestUsers  : Bool
  ||| AtMention or Name to comment on PRs after requesting review from users.
  commentOnRequest : CommentStrategy
  ||| If set to Jira, attempt to extract a Jira slug from branch names and use
  ||| that in the PR title.
  |||
  ||| If set to Github, attempt to extract a Github issue number from branch
  ||| names and use that in the PR body.
  branchParsing   : ParseBranchStrategy
  ||| Dictates whether issue modifying actions are taken against GitHub or Jira
  ||| when there is no other way to decide (e.g. creating a new issue based
  ||| only on the issue title)
  issuePreference : IssuePlatform
  ||| Default project and parent issue for new issues.
  issueConfig     : PlatformIssueConfig issuePreference
  ||| PR Title Slug position is whether a Jira slug should appear at the
  ||| beginning or end of a PR title. GitHub slugs only appear in the PR body
  ||| so this setting has no effect on them (currently).
  titleSlugPosition : TitleSlugPosition
  ||| If set, prefix new PR titles (by default suggestion only) with the given
  ||| string. For example, '[fix]'.
  bugfixPRTitlePrefix : Maybe String
  ||| Add a PR tree/chain to the PR body when creating a new PR that is not
  ||| `--into` the `mainBranch`.
  |||
  ||| This looks like e.g.
  |||   > ⨀ `main`
  |||   >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
  |||   >> **Fancy PR**
  |||   >>> ↖ `feature-2`
  addPrTreeDescription : Bool
  ||| Are the teams hand-picked? If so, only org members for those teams will
  ||| be cached and new team slugs will not be fetched during syncing because
  ||| the user has hand-picked the teams they care about.
  handPickedTeams      : Bool
  ||| Local cache of GitHub teams within the configured org.
  teamSlugs    : List String
  ||| Local cache of GitHub labels for the configured repo.
  repoLabels   : List String
  ||| Local cache of GitHub projects for the configured repo.
  repoProjects : List ProjectRef
  ||| Local cache of GitHub members within the configured org.
  orgMembers   : List String
  ||| A list of Pull Request numbers that should be ignored (specifically when
  ||| determining the results of the contribute command).
  ignoredPRs   : List Integer
  ||| A GitHub Personal Access Token. This value is only used if there is no
  ||| $GITHUB_PAT or $GH_TOKEN environment variable set. One of either the
  ||| environment variable or this config property must be set.
  githubPAT    : Maybe (Hidden String)
  ||| Generally not used for harmony actions which can rely on the concept of a
  ||| current (authenticated) user for any given GitHub request, but if shell
  ||| completion or some other action is only indirectly related to a GitHub
  ||| user then it may use this cached information.
  |||
  ||| This is the user's login or "slug"
  githubUser   : Maybe String
  ||| A Jira Personal Access Token. This value is only used if there is no
  ||| $JIRA_API_TOKEN or $ATLASSIAN_API_TOKEN environment variable set. Jira
  ||| features in harmony are entirely optional so this token is not required.
  jiraPAT    : Maybe (Hidden String)
  ||| Jira requests are authenticated against this user. Jira auth is only
  ||| needed when retrieving information about Jira tickets which means most
  ||| operations work without a Jira user at all. Jira features in harmony are
  ||| entirely optional.
  jiraUser     : Maybe String
  ||| Jira requests are made against this domain. Jira only needs to be
  ||| configured to request information about Jira tickets. Jira features in
  ||| harmony are entirely optional.
  jiraDomain   : Maybe String
  ||| Should Harmony print with colors fit for a dark terminal or a light
  ||| terminal?
  theme        : Theme
  ||| Configuration properties that are not written to a file.
  ephemeral    : Ephemeral -- not written out to file
  ||| Configuration properties that are written but not read back out again. These can be useful e.g. to be read by some other code (not the code that reads the Config)
  writeOnly    : WriteOnly

%name Config config

export
updateIssueConfig : Config -> (GithubIssueConfig -> GithubIssueConfig) -> (JiraIssueConfig -> JiraIssueConfig) -> Config
updateIssueConfig config@(MkConfig _ _ _ _ _ _ _ _ _ _ Github (GithubIssues x) _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) f g = { issuePreference := Github, issueConfig := GithubIssues (f x) } config
updateIssueConfig config@(MkConfig _ _ _ _ _ _ _ _ _ _ Jira (JiraIssues x) _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) f g = { issuePreference := Jira, issueConfig := JiraIssues (g x) } config

||| Failable version of updateIssueConfig
export
updateIssueConfig' : Config -> (GithubIssueConfig -> Maybe GithubIssueConfig) -> (JiraIssueConfig -> Maybe JiraIssueConfig) -> Maybe Config
updateIssueConfig' config@(MkConfig _ _ _ _ _ _ _ _ _ _ Github (GithubIssues x) _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) f g = 
  (\ic => { issuePreference := Github, issueConfig := GithubIssues ic } config) <$> (f x)
updateIssueConfig' config@(MkConfig _ _ _ _ _ _ _ _ _ _ Jira (JiraIssues x) _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) f g =
  (\ic => { issuePreference := Jira, issueConfig := JiraIssues ic } config) <$> (g x)

export
apiBaseUrl : (domain : String) -> String
apiBaseUrl "github.com" = "https://api.github.com"
apiBaseUrl domain       = "https://\{domain}/api/v3"

||| The API base URL as needed to configure Octokit.
export
(.apiBaseUrl) : Config -> String
config.apiBaseUrl = apiBaseUrl config.domain

--
-- Settable Properties Setup
--

data IsOpt = Optional | Required

data Options = Enum (List String) | Any IsOpt String

optionDoc : String -> Doc AnsiStyle
optionDoc = annotate (color Magenta) . pretty

optionsDoc : Options -> Doc AnsiStyle
optionsDoc = enclose "[" "]" . go
  where
    go : Options -> Doc AnsiStyle
    go (Enum strs) = hcat $ intersperse (pretty "/") $ optionDoc <$> strs
    go (Any Required str) = optionDoc str
    go (Any Optional str) = hcat [optionDoc "none", "/", optionDoc "any \{str}"]

(.enumeratedOptions) : Options -> List String
(.enumeratedOptions) (Enum strs) = strs
(.enumeratedOptions) (Any Optional str) = ["none"]
(.enumeratedOptions) (Any Required str) = []
--                                 ^
-- The string here describes the type of option so it is not itself one of the options.

booleanOptions : Options
booleanOptions = Enum ["true", "false"]

Help : Type
Help = (Options, String)

public export
data SettableProp : (name : String) -> (help : Help) -> Type where
  RequestTeams     : SettableProp
    "requestTeams"
    ( Config.booleanOptions
    , """
      Determines whether or not to request reviews from teams when \
      requesting individual reviewers from a team.
      """
    )
  RequestUsers     : SettableProp
    "requestUsers"
    ( Config.booleanOptions
    , """
      Determines whether or not to request reviews from an individual \
      user based on Harmony's heuristics when requestin review from teams. You \
      might want to disable `requestUsers` to allow GitHub to pick users to \
      request based on the team. This setting does not affect the ability to \
      request reviews from individual users withe Harmony's `+<username>` \
      syntax.
      """
    )
  CommentOnRequest : SettableProp
    "commentOnRequest"
    ( (Enum ["none", "name", "at-mention"])
    , """
      Determines whether- and how to comment on PR \
      indicating that Harmony chose a reviewer.
      """
    )
  ParseBranchStrategy : SettableProp
    "branchParsing"
    ( (Enum ["none", "jira", "github", "both"])
    , """
      Determines whether- and how to parse branch names for a prefix \
      to automatically add to a new PR's title or body to link the PR and \
      issue/ticket.
      """
    )
  IssuePreference : SettableProp
    "issuePreference"
    ( (Enum ["github"])
    , """
      Determines where new issues are created by default.
      """
    )
  SlugTitlePosition : SettableProp
    "titleSlugPosition"
    ( (Enum ["prefix", "suffix"])
    , """
      Determines whether Jira slugs are prepended or appended to PR titles. \
      Does not affect GitHub slugs which are added to PR bodies, not titles. \
      Prefixes are 'SLUG-1234 - ...' and Suffixes are '... (SLUG-1234)'.
      """
    )
  BugfixPRTitlePrefix : SettableProp
    "bugfixPRTitlePrefix"
    ( (Any Optional "string")
    , """
      A string to prefix default PR titles with when the branch the PR \
      is being created from is determined to be a bugfix branch (branch name \
      starts with 'bugfix'). For example, a common prefix is '[fix]'.
      """
    )
  AddPrTreeDescription : SettableProp
    "addPrTreeDescription"
    ( Config.booleanOptions
    , """
      Determines whether to add a tree of PRs to the description \
      for any PR that is into a branch other than the `mainBranch` configured.
      """
    )
  DefaultRemote      : SettableProp
    "defaultRemote"
    ( (Any Required "string")
    , "The name of the default Git remote to use (e.g. 'origin')."
    )
  MainBranch         : SettableProp
    "mainBranch"
    ( (Any Required "string")
    , "The name of the default Git base branch for new PRs."
    )
  DefaultProject     : SettableProp
    "defaultProject"
    ( (Any Optional "number")
    , """
      The project number of a default project to add new issues to. \
      You can leave this unset if you don't want new issues added to any project.`
      """
    )
  DefaultParentIssue : SettableProp
    "defaultParentIssue"
    ( (Any Optional "number")
    , """
      The issue number of a default issue to create new issues under. \
      You can leave this unset if you don't want new issues added to any parent issue.`
      """
    )
  ThemeProp          : SettableProp
    "theme"
    ( (Enum ["dark", "light"])
    , ""
    )
  GithubPAT          : SettableProp
    "githubPAT"
    ( (Any Optional "string")
    , """
      The Personal Access Token Harmony should use to authenticate \
      with GitHub. You can leave this unset if you want to set a PAT via the \
      GITHUB_PAT or GH_TOKEN environment variable.
      """
    )
  JiraPAT            : SettableProp
    "jiraPAT"
    ( (Any Optional "string")
    , """
      The Personal Access Token Harmony should use to authenticate \
      with Jira. You can leave this unset if you want to set a PAT via the \
      JIRA_API_TOKEN or ATLASSIAN_API_TOKEN environment variable. \
      There need not be any Jira configuration at all unless you are using \
      harmony to work with Jira tickets.
      """
    )
  JiraUser           : SettableProp
    "jiraUser"
    ( (Any Optional "string")
    , """
      The username to use to authenticate with Jira. There need not \
      be any Jira configuration at all unless you are using harmony to work \
      with Jira tickets.
      """
    )
  JiraDomain         : SettableProp
    "jiraDomain"
    ( (Any Optional "string")
    , """
      The Jira domain to use. There need not be any Jira configuration at \
      all unless you are using harmony to work with Jira tickets.
      """
    )

public export
SomeSettableProp : Type
SomeSettableProp = (n ** h ** SettableProp n h)

public export
propName : {n : _} -> SettableProp n h -> String
propName x = n

public export
propHelp : {h : _} -> SettableProp n h -> Doc AnsiStyle
propHelp x = optionsDoc (fst h) <++> reflow (snd h)

public export
propOptions : {h : _} -> SettableProp n h -> List String
propOptions x = (fst h).enumeratedOptions

export
propIsOptional : {h :_} -> SettableProp n h -> Bool
propIsOptional x = 
  case (fst h) of
       (Any Optional _) => True
       _ => False

getConsAndStrName : Name -> Elab (Name, TTImp)
getConsAndStrName nm = do
  [(fnm, imp)] <- getType nm
    | _ => failAt EmptyFC "Name was ambiguous"
  -- we look for two application patterns below because longer strings become
  -- applications of  fromStringLiteral and shorter strings are inlined:
  case imp of
    (IApp _ (IApp _ _ (IApp _ _ strName)) _) => pure (fnm, strName)
    -- ^ (SettableProp (fromStringLiteral "jiraUser")) description
    (IApp _ (IApp _ _ strName) _) => pure (fnm, strName)
    -- ^ (SettableProp "jiraUser") description
    i => failAt EmptyFC (show i)

export
settablePropNamed : (name : String) -> Maybe (Exists (SettableProp name))
settablePropNamed name = 
  %runElab ( do
      conss <- getCons `{ Data.Config.SettableProp }
      pairs <- traverse getConsAndStrName conss
      check $ elabCase' `( name ) `( String ) pairs mkClause (PatClause EmptyFC (Implicit EmptyFC True) `( Nothing ))
    )
  where
    mkClause : (Name, TTImp) -> Util.Reflection.Clause TTImp
    mkClause (nm, str) = 
      let name' := IVar EmptyFC nm
          evidence = `( Just (Evidence _ ~name') )
      in  MkClause str evidence

namespace SettablePropNamedProperties
  settablePropNamedOnto : (p : SettableProp n h) -> Config.settablePropNamed n === (Just $ Evidence h p)
  settablePropNamedOnto prop = %runElab ( do
      cons <- getCons `{ Data.Config.SettableProp }
      check $ elabCase `( prop ) `( Data.Config.SettableProp n h )
                       cons (\name => (MkClause name `( Refl )))
    )

export
reifyProp' : SettableProp name h -> (h ** SettableProp name h)
reifyProp' prop = %runElab ( do
            cons <- getCons `{ Data.Config.SettableProp }
            check $ elabCase `( prop ) `( Data.Config.SettableProp name h )
                             cons (\name => let name' = IVar EmptyFC name
                                            in  (MkClause name `( (_ ** ~name') )))
          )

export
reifyProp : Exists (SettableProp name) -> (h ** SettableProp name h)
reifyProp (Evidence h prop) = %runElab ( do
            cons <- getCons `{ Data.Config.SettableProp }
            check $ elabCase `( prop ) `( Data.Config.SettableProp name h )
                             cons (\name => let name' = IVar EmptyFC name
                                            in  (MkClause name `( (_ ** ~name') )))
          )

settableProps : List SomeSettableProp
settableProps = %runElab ( do
                  conss <- getCons `{ Data.Config.SettableProp }
                  let prop = (\name => let name' = IVar EmptyFC name
                                        in  `( (_ ** _ ** ~name') ))
                  traverse check (prop <$> conss)
                )

namespace SettablePropsProperties
  settablePropsCovering : (p : SettableProp n h) -> Elem (n ** h ** p) Config.settableProps
  settablePropsCovering prop = %runElab ( do
      conss <- getCons `{ Data.Config.SettableProp }
      check $ elabCase `( prop ) `( Data.Config.SettableProp n h )
                       conss (\name => (MkClause name `( %search )))
    )

propName' : SomeSettableProp -> String
propName' (_ ** _ ** p) = propName p

propHelp' : SomeSettableProp -> Doc AnsiStyle
propHelp' (_ ** _ ** p) = propHelp p

export
settablePropNames : List String
settablePropNames = propName' <$> settableProps

export
settablePropNamesAndHelp : List (String, Doc AnsiStyle)
settablePropNamesAndHelp = (\p => (propName' p, propHelp' p)) <$> settableProps

export
longestSettablePropName : Nat
longestSettablePropName = foldr max 0 $ (length . propName') <$> settableProps

--
-- Accessors
-- 

export
(.filepath) : Config -> String
config.filepath = config.ephemeral.filepath

export
(.ttyStdout) : Config -> Bool
config.ttyStdout = config.ephemeral.ttyStdout

export
(.colors) : Config -> Bool
config.colors = config.ephemeral.colors

export
(.columns) : Config -> Nat
config.columns = config.ephemeral.columns

export
(.editor) : Config -> Maybe String
config.editor = config.ephemeral.editor

export
(.verbosity) : Config -> VerbosityLevel
config.verbosity = config.ephemeral.verbosity

--
-- Show / Pretty
--

export 
render : Config -> Doc AnsiStyle
render config = vsep
  [ "             version:" <++> (pretty $ config.writeOnly.version)
  , "           updatedAt:" <++> (pretty $ show config.updatedAt)
  , "               theme:" <++> (pretty $ show config.theme)
  , "              domain:" <++> (pretty $ config.domain)
  , "         org or user:" <++> (pretty $ config.org)
  , "                repo:" <++> (pretty $ config.repo)
  , "       defaultRemote:" <++> (pretty $ config.defaultRemote)
  , "          mainBranch:" <++> (pretty $ config.mainBranch)
  , "      defaultProject:" <++> (pretty $ showDefaultProject config.issueConfig)
  , "  defaultParentIssue:" <++> (pretty $ showDefaultParentIssue config.issueConfig)
  , "        requestTeams:" <++> (pretty $ show config.requestTeams)
  , "        requestUsers:" <++> (pretty $ show config.requestUsers)
  , "    commentOnRequest:" <++> (pretty $ show config.commentOnRequest)
  , "       branchParsing:" <++> (pretty $ show config.branchParsing)
  , "    issuePreference :" <++> (pretty $ show config.issuePreference)
  , "   titleSlugPosition:" <++> (pretty $ show config.titleSlugPosition)
  , " bugfixPRTitlePrefix:" <++> (pretty $ maybe "Not set" show config.bugfixPRTitlePrefix)
  , "addPrTreeDescription:" <++> (pretty $ show config.addPrTreeDescription)
  , "     handPickedTeams:" <++> (pretty $ show config.handPickedTeams)
  , "           teamSlugs:" <++> (pretty $ newlineList config.teamSlugs)
  , "          repoLabels:" <++> (pretty $ newlineList $ show <$> config.repoLabels)
  , "        repoProjects:" <++> (pretty $ newlineList $ show <$> config.repoProjects)
  , "          orgMembers:" <++> (pretty $ newlineList $ config.orgMembers)
  , "          ignoredPRs:" <++> (pretty $ newlineList $ show <$> config.ignoredPRs)
  , "           githubPAT:" <++> (pretty $ personalAccessToken GitHub)
  , "          githubUser:" <++> (pretty $ maybe "Not set" id config.githubUser)
  , "             jiraPAT:" <++> (pretty $ personalAccessToken Jira)
  , "            jiraUser:" <++> (pretty $ maybe "Not set" id config.jiraUser)
  , "          jiraDomain:" <++> (pretty $ maybe "Not set" id config.jiraDomain)
  ]
      where
        data Provider = Jira | GitHub

        personalAccessToken : Provider -> String
        personalAccessToken Jira = maybe "Not required and not set (will use $JIRA_API_TOKEN or $ATLASSIAN_API_TOKEN environment variable)" show config.jiraPAT
        personalAccessToken GitHub = maybe "Not set (will use $GITHUB_PAT or $GH_TOKEN environment variable)" show config.githubPAT

        spacer : String
        spacer = "                      "

        newlineList : List String -> String
        newlineList []   = "none"
        newlineList strs =
          let maxLength = foldr (max . String.length) 0 strs
              padding = 2 + maxLength
          in go padding strs

          where
            go : Nat -> List String -> String
            go _ [] = ""
            go _ [str] = str
            go padding (str1 :: str2 :: rest) = 
              let between = replicate (padding `minus` (length str1)) ' '
                  line = "\{str1}\{between}\{str2}"
              in  case rest of
                       [] => line
                       _ => line ++ "\n\{spacer}" ++ (go padding rest)

export
Show Config where
  show = renderString . layoutUnbounded . unAnnotate . render

--
-- JSON Serialization
--

export
json : Config -> JSON
json (MkConfig updatedAt domain org repo defaultRemote mainBranch
               requestTeams requestUsers
               commentOnRequest branchParsing issuePreference issueConfig titleSlugPosition
               bugfixPRTitlePrefix addPrTreeDescription handPickedTeams
               teamSlugs repoLabels repoProjects orgMembers ignoredPRs
               githubPAT githubUser jiraPAT jiraUser jiraDomain theme _
               writeOnly) =
  JObject [
      ("requestTeams"         , JBool requestTeams)
    , ("requestUsers"         , JBool requestUsers)
    , ("commentOnRequest"     , JString $ show commentOnRequest)
    , ("branchParsing"        , JString $ show branchParsing)
    , ("issuePreference"      , JString $ show issuePreference)
    , ("titleSlugPosition"    , JString $ show titleSlugPosition)
    , ("bugfixPRTitlePrefix"  , maybe JNull JString bugfixPRTitlePrefix)
    , ("addPrTreeDescription" , JBool addPrTreeDescription)
    , ("domain"               , JString domain)
    , ("org"                  , JString org)
    , ("repo"                 , JString repo)
    , ("defaultRemote"        , JString defaultRemote)
    , ("mainBranch"           , JString mainBranch)
    , ("defaultProject"       , defaultProject)
    , ("defaultParentIssue"   , defaultParentIssue)
    , ("theme"                , JString $ show theme)
    , ("orgMembers"           , JArray $ JString <$> sort orgMembers)
    , ("handPickedTeams"      , JBool handPickedTeams)
    , ("teamSlugs"            , JArray $ JString <$> sort teamSlugs)
    , ("repoLabels"           , JArray $ JString <$> sort repoLabels)
    , ("repoProjects"         , JArray $ json <$> sort repoProjects)
    , ("ignoredPRs"           , JArray $ JInteger . cast <$> sort ignoredPRs)
    , ("githubPAT"            , maybe JNull (JString . expose) githubPAT)
    , ("githubUser"           , maybe JNull JString githubUser)
    , ("jiraPAT"              , maybe JNull (JString . expose) jiraPAT)
    , ("jiraUser"             , maybe JNull JString jiraUser)
    , ("jiraDomain"           , maybe JNull JString jiraDomain)
    , ("updatedAt"            , JInteger $ cast updatedAt)
    , ("version"              , JString $ writeOnly.version)
    ]

    where
      defaultProject : JSON
      defaultProject = case issueConfig of
                            (JiraIssues x)  => maybe JNull JString (x.defaultProject)
                            (GithubIssues x) => maybe JNull json (x.defaultProject)

      defaultParentIssue : JSON
      defaultParentIssue = case issueConfig of
                                (JiraIssues x)  => maybe JNull JString (x.defaultParentIssue)
                                (GithubIssues x) => maybe JNull JInteger (x.defaultParentIssue)

--
-- JSON Parsing
--

export
parseConfig : (ephemeral : Ephemeral) -> (filecontents : String) -> Either String Config
parseConfig ephemeral = (mapFst (const "Failed to parse JSON") . parseJSON Virtual) >=> parseConfigJson
  where
    parseConfigJson : JSON -> Either String Config
    parseConfigJson (JObject config) = do [   updatedAt
                                            , org
                                            , repo
                                            , mainBranch
                                            , teamSlugs
                                            , orgMembers
                                            , defaultRemote
                                            , bugfixPrefix
                                            , repoLabels
                                            , ignoredPRs
                                            , requestTeams
                                            , requestUsers
                                            , commentOnRequest
                                            , branchParsing
                                            , theme
                                            , prTree
                                            ] <-
                                            lookupAll [
                                                "updatedAt"
                                              , "org"
                                              , "repo"
                                              , "mainBranch"
                                              , "teamSlugs"
                                              , "orgMembers"
                                              , "defaultRemote"
                                              , "bugfixPRTitlePrefix"
                                              , "repoLabels"
                                              , "ignoredPRs"
                                              , "requestTeams"
                                              , "requestUsers"
                                              , "commentOnRequest"
                                              , "branchParsing"
                                              , "theme"
                                              , "addPrTreeDescription"
                                              ] config
                                          let maybeGithubPAT = lookup "githubPAT" config
                                          let maybeGithubDomain = lookup "domain" config
                                          let maybeHandPickedTeams = lookup "handPickedTeams" config
                                          let maybeGithubUser = lookup "githubUser" config
                                          let maybeJiraPAT = lookup "jiraPAT" config
                                          let maybeJiraUser = lookup "jiraUser" config
                                          let maybeJiraDomain = lookup "jiraDomain" config
                                          let maybeRepoProjects = lookup "repoProjects" config
                                          let maybeTitleSlugPosition = lookup "titleSlugPosition" config
                                          let maybeIssuePreference = lookup "issuePreference" config
                                          ua <- cast <$> integer updatedAt
                                          dom <- maybe (Right "github.com") string maybeGithubDomain
                                          -- TODO 9.0.0: Make domain required part of config file
                                          --             domain lookup can be moved to the required lookupAll above.
                                          o  <- string org
                                          r  <- string repo
                                          dr <- string defaultRemote
                                          mb <- string mainBranch
                                          at <- bool requestTeams
                                          au <- bool requestUsers
                                          ca <- commentConfig commentOnRequest
                                          bp <- branchConfig branchParsing
                                          ipr <- maybe (Right Github) issuePlatform maybeIssuePreference
                                          -- TODO 10.0.0: Make issuePreference required part of config file (default to Github)
                                          --              issuePreference lookup can be moved to the required lookupAll above.
                                          icfg <- parsePlatformIssueConfig ipr config
                                          tsp <- maybe (Right Prefix) titleSlugConfig maybeTitleSlugPosition
                                          -- TODO 10.0.0: Make titleSlugPosition required part of config file (default to Prefix)
                                          --              titleSlugPosition lookup can be moved to the required lookupAll above.
                                          prt <- bool prTree
                                          rp <- maybe (Right []) (array parseProjectRef) maybeRepoProjects
                                          -- TODO 9.0.0: Make repoProjects required part of config file (default to [])
                                          --             repoProjects lookup can be moved to the required lookupAll above.
                                          hpt <- maybe (Right False) bool maybeHandPickedTeams
                                          -- TODO 9.0.0: Make handPickedTeams required part of config file
                                          --             handPickedTeams lookup can be moved to the required lookupAll above.
                                          ts <- array string teamSlugs
                                          rl <- array string repoLabels
                                          om <- array string orgMembers
                                          ip <- array integer ignoredPRs
                                          gp <- maybe (Right Nothing) (optional string) maybeGithubPAT
                                          gu <- maybe (Right Nothing) (optional string) maybeGithubUser
                                          jp <- maybe (Right Nothing) (optional string) maybeJiraPAT
                                          ju <- maybe (Right Nothing) (optional string) maybeJiraUser
                                          jd <- maybe (Right Nothing) (optional string) maybeJiraDomain
                                          bf <- optional string bugfixPrefix
                                          th <- (stringy "dark or light" parseString) theme
                                          pure $ MkConfig {
                                              updatedAt            = ua
                                            , domain               = dom
                                            , org                  = o
                                            , repo                 = r
                                            , defaultRemote        = dr
                                            , mainBranch           = mb
                                            , requestTeams         = at
                                            , requestUsers         = au
                                            , handPickedTeams      = hpt
                                            , teamSlugs            = ts
                                            , repoLabels           = rl
                                            , repoProjects         = rp
                                            , commentOnRequest     = ca
                                            , branchParsing        = bp
                                            , issuePreference      = ipr
                                            , issueConfig          = icfg
                                            , titleSlugPosition    = tsp
                                            , bugfixPRTitlePrefix  = bf
                                            , addPrTreeDescription = prt
                                            , orgMembers           = om
                                            , ignoredPRs           = ip
                                            , githubPAT            = (map Hide) gp
                                            , githubUser           = gu
                                            , jiraPAT              = (map Hide) jp
                                            , jiraUser             = ju
                                            , jiraDomain           = jd
                                            , theme                = th
                                            , ephemeral            = ephemeral
                                            , writeOnly            = MkWriteOnly appVersion
                                            }
      where
        exactlyOneOf : String -> String -> Either String JSON
        exactlyOneOf key1 key2 = do
          let maybeKey1 = lookup key1 config
          let maybeKey2 = lookup key2 config
          case (maybeKey1, maybeKey2) of
               (Nothing, Nothing) => 
                 Left "Expected config JSON to contain either the '\{key1}' key (deprecated) or the '\{key2}' key (newer)."
               (Nothing, (Just value)) => Right value
               ((Just value), Nothing) => Right value
               ((Just _), (Just _)) => 
                 Left "Expected config JSON to contain only one of the '\{key1}' key (deprecated) or the '\{key2}' key (newer). Found values for both."

    parseConfigJson (JArray _) = Left "Expected config JSON to be an Object, not an array."
    parseConfigJson _          = Left "Expected config JSON to be an Object."

export
filename : String
filename = "harmony.json"

public export
simpleDefaults : Config
simpleDefaults = 
    MkConfig {
        updatedAt            = 0
      , domain               = "github.com"
      , org                  = "org"
      , repo                 = "repo"
      , defaultRemote        = "origin"
      , mainBranch           = "main"
      , requestTeams         = True
      , requestUsers         = True
      , handPickedTeams      = False
      , teamSlugs            = []
      , repoLabels           = []
      , repoProjects         = []
      , commentOnRequest     = None
      , branchParsing        = None
      , issuePreference      = Github
      , issueConfig          = GithubIssues (MkIssueConfig Nothing Nothing)
      , titleSlugPosition    = Prefix
      , bugfixPRTitlePrefix  = Nothing
      , addPrTreeDescription = False
      , orgMembers           = []
      , ignoredPRs           = []
      , githubPAT            = Nothing
      , githubUser           = Nothing
      , jiraPAT              = Nothing
      , jiraUser             = Nothing
      , jiraDomain           = Nothing
      , theme                = Dark
      , ephemeral            = MkEphem "path/to/repo" False False 200 Nothing normal
      , writeOnly            = MkWriteOnly appVersion
      }

