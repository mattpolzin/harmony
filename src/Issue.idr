module Issue

import Data.Config
import Data.GHIssue
import Data.Project
import Data.Promise
import Data.String
import Data.List

import Config

import FFI.GitHub
import System.File
import Util.Prompting
import Util
import Util.ShellCompletion
import Theme

import Text.PrettyPrint.Prettyprinter
import Text.PrettyPrint.Prettyprinter.Util
import Text.PrettyPrint.Prettyprinter.Render.Terminal

import Language.Reflection
import Derive.Prelude

%default total

%language ElabReflection

public export
data CLIIssuePrefix = Hashtag String | Percent String

export
getCLIIssuePrefix : String -> Maybe CLIIssuePrefix
getCLIIssuePrefix str =
  case (strM str) of
      StrNil => Nothing
      (StrCons '#' str) => Just $ Hashtag str
      (StrCons '%' str) => Just $ Percent str
      (StrCons '\\' str) => if "#" `isPrefixOf` str then Just (Hashtag $ drop 1 str) else Nothing
      (StrCons _ _) => Nothing

public export
data IssueCategory = Bugfix | Feature

public export
data IssueIdent = NoInfo
                | GHIssueTitle String
                | GHIssueNumber String
                | JiraIssueSlug String

%runElab derive `{IssueIdent} [Eq, Show]

export
Show IssueCategory where
  show Bugfix = "Bugfix"
  show Feature = "Feature"

maybeParentIssuePrompt : Config =>
                         Octokit =>
                         Promise' (Maybe GHIssue)
maybeParentIssuePrompt @{config} = go config.issueConfig
  where
    clearDefaultPrompt : GHIssue -> Promise' ()
    clearDefaultPrompt issue = do
      putStrLn ""
      True <- yesNoPrompt {defaultAnswer = False}
                           "Do you want to clear the current default parent issue (\{show issue})?"
        | False => pure ()
      
      ignore (clearDefaultParentIssue config)

    goWithIssueNum : (issueNum : Integer) -> Promise' (Maybe GHIssue)
    goWithIssueNum issueNum = do
      issue <- getIssue config.org config.repo (show issueNum)
      
      True <- yesNoPrompt "Would you like your new issue to be a sub-issue of \{show issue}?"
        | False => do clearDefaultPrompt issue
                      pure Nothing
      pure $ Just issue

    go : PlatformIssueConfig i -> Promise' (Maybe GHIssue)
    go (JiraIssues _) = pure Nothing
    go (GithubIssues c) =
          case c.defaultParentIssue of
               Nothing => pure Nothing
               Just defaultParentIssueNum => goWithIssueNum defaultParentIssueNum

export
createNewIssueWithMessage : Config =>
                            Octokit =>
                            (message : String)
                         -> (baseBranchGuess : String)
                         -> (issueTitle : Maybe String)
                         -> (project : Maybe ProjectRef)
                         -> Promise' GHIssue
createNewIssueWithMessage @{config} message baseBranchGuess issueTitle' project = do
  let Github = config.issuePreference
    | Jira => reject "issue creation is only supported for Github currently"
  when (config.branchParsing == Jira) $ do
    renderIO $
      theme Warning (reflow """
                            You are about to create a GitHub issue \
                            (but branch parsing is configured for Jira)\
                            """)
    True <- yesNoPrompt "Do you want to continue?"
      | False => reject "Issue creation aborted."
    pure ()

  putStrLn message
  putStrLn ""

  parentIssue <- maybeParentIssuePrompt

  issueTitle <-
    case issueTitle' of
         Just title => pure title
         Nothing    => do
            putStrLn "What would you like the issue title to be?"
            trim <$> getLine

  let bodyPrefix = comments

  issueBody <- case config.editor of
                    Nothing => inlineDescription issuePrompt bodyPrefix
                    Just ed => either (const "") id <$>
                                 editorDescription ed Nothing bodyPrefix

  createIssue config.org config.repo project (reference <$> parentIssue) issueTitle issueBody
    where
      issuePrompt : String
      issuePrompt = "What would you like the issue description to be (two blank lines to finish)?"

      baseBranchComment : Maybe String
      baseBranchComment =
        if baseBranchGuess /= config.mainBranch
           then Just $ GHIssue.baseBranchComment baseBranchGuess
           else Nothing

      closeIssueWithBranchComment : String
      closeIssueWithBranchComment = GHIssue.closeWithPRComment True

      comments = 
        unlines $ catMaybes
          [ baseBranchComment
          , Just closeIssueWithBranchComment
          ]

showIssueOption : GHIssue -> Doc AnsiStyle
showIssueOption issue =
  vsep [ enclose "[" "]" (annotate (color Green) . pretty $ show issue.number) <+> ":"
       , indent 2 $ reflow issue.body
       ]

ambiguousIssueOptions : List GHIssue -> Doc AnsiStyle
ambiguousIssueOptions issues =
    vsep $ [ annotate underline $ annotate [Reset] "Possible Issues:"
           ] ++ (showIssueOption <$> issues)

export
getIssueByTitle : Config =>
                  Octokit =>
                  (title : String)
               -> Promise' GHIssue
getIssueByTitle @{config} title = do
  issues <- listIssues config.org config.repo 100
  let [issue] = filter (\i => i.title == title || i.title == unslugify title) issues
    | [] => reject "Issue with title '\{title}' was not one of the 100 most recent issues."
    | issues => reject """
                       Issue title '\{title}' is ambiguous. You'll have to use an issue number.

                       \{renderString $ ambiguousIssueOptions issues}
                       """
  pure issue
