module Commands.Quick

import Data.Config
import Data.GHIssue
import Data.JiraIssue
import Data.Issue
import Data.List
import public Data.Project
import Data.Promise
import Data.String

import Issue

import FFI.GitHub
import FFI.Jira
import System.File
import System.Git
import Util
import Util.Prompting
import Util.ShellCompletion

%default total

replacedCharacters : List Char
replacedCharacters = [' ', '(', ')', '[', ']', '`']

shouldReplace : Char -> Bool
shouldReplace c = foldr (\m,acc => acc || c == m) False replacedCharacters

replaceUnsafeChars : List Char -> List Char
replaceUnsafeChars = foldr go []
  where
    go : (next : Char) -> (acc : List Char) -> List Char
    go next acc with (shouldReplace next)
      -- 1. don't replace the char
      go next acc | False = next :: acc
      -- 2. delete it at the end of a string
      go next []  | True = []
      -- 3. replacement character just encountered, delete char
      go next acc@('-' :: _) | True = acc
      -- 4. replace char with replacement character
      go next acc@(_   :: _) | True = '-' :: acc

dropFirstIf : (Char -> Bool) -> List Char -> List Char
dropFirstIf f [] = []
dropFirstIf f (x :: xs) = if f x then xs else (x :: xs)

branchSafeChars : String -> String
-- branchSafeChars = pack . replaceWhen shouldReplace '-' . unpack
branchSafeChars = pack . dropFirstIf (== '-') . replaceUnsafeChars . unpack

||| In order to support tab completion of multi-word project titles, spaces
||| have been turned into another character to "slugify" the labels. Still, it
||| is possible the user has entered a project title that literally contains
||| the character used during slugification, so to unslugify, we first see if a
||| project appears in the configured list of projects. If it does then we use
||| it exactly but if it doesn't then we unslugify it before using it.
export
projectFromUnsluggifiedTitle : (configProjectRefs : List ProjectRef)
                            -> (slugifiedTitle : String)
                            -> Maybe ProjectRef
projectFromUnsluggifiedTitle configProjects slugifiedTitle =
  case findByTitle slugifiedTitle of
       Just project => Just project
       Nothing      => findByTitle $ unslugify slugifiedTitle
  where
    findByTitle : String -> Maybe ProjectRef
    findByTitle title = find (\p => (p.title == title)) configProjects 

branchNameSuggestion : String -> String
branchNameSuggestion = toLower . branchSafeChars

createNewIssue : Config =>
                 Octokit =>
                 (baseBranchGuess : String)
              -> (issueTitle : Maybe String)
              -> (project : Maybe ProjectRef)
              -> Promise' GHIssue
createNewIssue = createNewIssueWithMessage "Creating a new GitHub issue and branch."

forgetGH : GHIssue -> AnyIssue
forgetGH issue = MkI issue.reference

forgetJira : JiraIssueRef -> AnyIssue
forgetJira ref = MkI ref

||| Quickly create a branch to go along with a new or existing GitHub issue.
export
quickStartNewWork : Config =>
                    Octokit =>
                    Maybe Jira
                 -> IssueCategory
                 -> (issueIdent : IssueIdent)
                 -> {default Nothing project : Maybe ProjectRef}
                 -> Promise' ()
quickStartNewWork @{config} jira issueCategory issueIdent {project} = do
  -- We guess that the base branch is possibly the branch
  -- checked out when the new issue is being created.
  baseBranchGuess <- currentBranch
  let createIssue = createNewIssue baseBranchGuess

  MkI issue <- case issueIdent of
                    NoInfo                   => forgetGH <$> createIssue Nothing project
                    GHIssueTitle  issueTitle => forgetGH <$> createIssue (Just issueTitle) project
                    GHIssueNumber issueNum   => forgetGH <$> getIssue config.org config.repo issueNum
                    JiraIssueSlug issueSlug  => do
                      case jira of
                           Just _  => forgetJira <$> getIssueRef issueSlug
                           Nothing => reject "Jira tickets (%SLUG-1234) cannot be used without Jira credentials and domain configured"

  let branchTemplate = "\{branchPrefix}/\{issue.identifier}/"
  let defaultBranchSlug = branchNameSuggestion issue.title
  let defaultBranchName = branchTemplate ++ defaultBranchSlug
  putStrLn "What would you like the branch to be named? \{enterForDefaultStr defaultBranchName}"
  putStr branchTemplate
  branchSlug <- orIfEmpty (Just defaultBranchSlug) . trim <$> getLine
  
  checkoutBranch {b=New} "\{branchTemplate}\{branchSlug}"

  where
    branchPrefix : String
    branchPrefix = toLower $ show issueCategory
