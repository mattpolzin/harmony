module Commands.PullRequest.Test

import Data.Config
import Data.Date
import Data.JiraIssue
import Data.Promise
import Data.PullRequest
import Data.Theme

import Commands.PullRequest

-- testing
import Hedgehog
import TTest
--

namespace PrCreationUrl
  withoutIntoBranch : prCreationUrl "domain" "org" "repo" "branch" Nothing === "https://domain/org/repo/compare/branch?expand=1"
  withoutIntoBranch = Refl

  withIntoBranch : prCreationUrl "domain" "org" "repo" "branch" (Just "main") === "https://domain/org/repo/compare/main...branch?expand=1"
  withIntoBranch = Refl

namespace RemoveCommentTags
  withoutTags : removeCommentTags "Hello.\nHi Hello\n" ==> "Hello.\nHi Hello\n"
  withoutTags = MkTTest

  withTags : removeCommentTags "<!-- Hello.\nHi Hello\n-->\n" ==> " Hello.\nHi Hello\n"
  withTags = MkTTest

namespace IssueBodyPrefix
  relatedToIssueStrTest : (bugfix : Bool)
                        -> relatedToIssueStr False bugfix "123" === "Related to #123"
  relatedToIssueStrTest _ = Refl

  relatedToIssueStrTest2 : relatedToIssueStr True True "123" === "Fixes #123"
  relatedToIssueStrTest2 = Refl

  relatedToIssueStrTest3 : relatedToIssueStr True False "123" === "Closes #123"
  relatedToIssueStrTest3 = Refl

namespace JiraInferredBranchInfo
  prefixTitle : jiraInferredBranchInfo' Prefix (Just "PROJ-1234") ==> MkInferredData (Just "PROJ-1234 - ") Nothing Nothing Nothing Nothing
  prefixTitle = MkTTest

  suffixTitle : jiraInferredBranchInfo' Suffix (Just "PROJ-1234") ==> MkInferredData Nothing (Just "(PROJ-1234)") Nothing Nothing Nothing
  suffixTitle = MkTTest

namespace JiraBodyPrefixStr
  mockIssue : JiraIssue
  mockIssue = MkIssue { id = "1234"
                      , key = "PROJ-1234"
                      , summary = "Issue Summary (Title)"
                      , description = "This describes the issue without html comments."
                      }

  test : jiraBodyPrefixStr JiraBodyPrefixStr.mockIssue "test.atlassian.net"
    ==> """
        <!--
        ## Jira Issue
        Issue Summary (Title)
        --
        This describes the issue without html comments.

        -->
        Related to [PROJ-1234](https://test.atlassian.net/browse/PROJ-1234)
        """
  test = MkTTest

namespace RenderPrTree
  config : Config
  config =
    { addPrTreeDescription := True } simpleDefaults

  noPrs : renderPrTree @{RenderPrTree.config} Markdown (prTree (Just "feature-1") Nothing [] [] "main")
            ==> """
                > ⨀ `main`
                >> ↖ `feature-1`
                
                """
  noPrs = MkTTest

  noPrsShell : renderPrTree @{RenderPrTree.config} Shell (prTree (Just "feature-1") Nothing [] [] "main")
            ==> """
                 ⨀ main
                     ↖ feature-1
                
                """
  noPrsShell = MkTTest

  mkPr : Integer -> String -> PullRequest
  mkPr num headRef = MkPullRequest num "Fancy PR" (MkDate 2025 01 01) False "" Open [] headRef ""

  onePr : renderPrTree @{RenderPrTree.config} Markdown (prTree (Just "feature-2") Nothing [] [mkPr 123 "feature-1"] "main")
            ==> """
                > ⨀ `main`
                >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
                >> **Fancy PR**
                >>> ↖ `feature-2`

                """
  onePr = MkTTest

  onePrShell : renderPrTree @{RenderPrTree.config} Shell (prTree (Just "feature-2") Nothing [] [mkPr 123 "feature-1"] "main")
            ==> """
                 ⨀ main
                     ↖ Fancy PR
                       ├ feature-1
                       └ https://github.com/org/repo/pull/123
                         ↖ feature-2

                """
  onePrShell = MkTTest

  onePrPlusTitle : renderPrTree @{RenderPrTree.config} Markdown (prTree (Just "feature-2") (Just "Title") [] [mkPr 123 "feature-1"] "main")
            ==> """
                > ⨀ `main`
                >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
                >> **Fancy PR**
                >>> ↖ `feature-2`
                >>> **Title**

                """
  onePrPlusTitle = MkTTest

  onePrPlusTitleShell : renderPrTree @{RenderPrTree.config} Shell (prTree (Just "feature-2") (Just "Title") [] [mkPr 123 "feature-1"] "main")
            ==> """
                 ⨀ main
                     ↖ Fancy PR
                       ├ feature-1
                       └ https://github.com/org/repo/pull/123
                         ↖ Title

                """
  onePrPlusTitleShell = MkTTest

  onePrNoLeaf : renderPrTree @{RenderPrTree.config} Markdown (prTree Nothing Nothing [] [mkPr 123 "feature-1"] "main")
                  ==> """
                      > ⨀ `main`
                      >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
                      >> **[[** -> _you are here_ <- **]]**
                      >> **Fancy PR**

                      """
  onePrNoLeaf = MkTTest

  onePrNoLeafShell : renderPrTree @{RenderPrTree.config} Shell (prTree Nothing Nothing [] [mkPr 123 "feature-1"] "main")
                  ==> """
                       ⨀ main
                           ↖ ▪ Fancy PR
                             ├ feature-1
                             └ https://github.com/org/repo/pull/123

                      """
  onePrNoLeafShell = MkTTest

  onePrAboveOneBelowNoLeaf : renderPrTree @{RenderPrTree.config} Markdown (prTree Nothing Nothing [PRTBranch (mkPr 456 "feature-2") []] [mkPr 123 "feature-1"] "main")
                  ==> """
                      > ⨀ `main`
                      >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
                      >> **[[** -> _you are here_ <- **]]**
                      >> **Fancy PR**
                      >>> ↖ `feature-2` (https://github.com/org/repo/pull/456)
                      >>> **Fancy PR**


                      """
  onePrAboveOneBelowNoLeaf = MkTTest

  onePrAboveOneBelowNoLeafShell : renderPrTree @{RenderPrTree.config} Shell (prTree Nothing Nothing [PRTBranch (mkPr 456 "feature-2") []] [mkPr 123 "feature-1"] "main")
                  ==> """
                       ⨀ main
                           ↖ ▪ Fancy PR
                             ├ feature-1
                             └ https://github.com/org/repo/pull/123
                               ↖ Fancy PR
                                 ├ feature-2
                                 └ https://github.com/org/repo/pull/456

                      """
  onePrAboveOneBelowNoLeafShell = MkTTest

  downstreamTree : PullRequestTree
  downstreamTree = PRTBranch (mkPr 456 "feature-2") [PRTBranch (mkPr 789 "feature-3") [PRTBranch (mkPr 101 "feature-4") []], PRTBranch (mkPr 202 "feature-5") [PRTLeaf]]

  prWithDownstreamTree : renderPrTree @{RenderPrTree.config} Markdown (prTree Nothing Nothing [RenderPrTree.downstreamTree] [mkPr 123 "feature-1"] "main")
                  ==> """
                      > ⨀ `main`
                      >> ↖ `feature-1` (https://github.com/org/repo/pull/123)
                      >> **[[** -> _you are here_ <- **]]**
                      >> **Fancy PR**
                      >>> ↖ `feature-2` (https://github.com/org/repo/pull/456)
                      >>> **Fancy PR**
                      >>>> ↖ `feature-3` (https://github.com/org/repo/pull/789)
                      >>>> **Fancy PR**
                      >>>>> ↖ `feature-4` (https://github.com/org/repo/pull/101)
                      >>>>> **Fancy PR**

                      >>>> ↖ `feature-5` (https://github.com/org/repo/pull/202)
                      >>>> **Fancy PR**

                      """
  prWithDownstreamTree = MkTTest

  prWithDownstreamTreeShell : renderPrTree @{RenderPrTree.config} Shell (prTree Nothing Nothing [RenderPrTree.downstreamTree] [mkPr 123 "feature-1"] "main")
                  ==> """
                       ⨀ main
                           ↖ ▪ Fancy PR
                             ├ feature-1
                             └ https://github.com/org/repo/pull/123
                               ↖ Fancy PR
                                 ├ feature-2
                                 └ https://github.com/org/repo/pull/456
                                   ↖ Fancy PR
                                     ├ feature-3
                                     └ https://github.com/org/repo/pull/789
                                       ↖ Fancy PR
                                         ├ feature-4
                                         └ https://github.com/org/repo/pull/101
                                   ↖ Fancy PR
                                     ├ feature-5
                                     └ https://github.com/org/repo/pull/202

                      """
  prWithDownstreamTreeShell = MkTTest
