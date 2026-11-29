module Data.JiraIssue

import Data.Date
import Data.Issue
import Data.Either
import Data.List
import Data.String
import Data.Vect
import JSON.Parser
import Language.JSON.Accessors

import Debug.Trace

import Util.String

%default total

public export
record JiraIssueRef where
  constructor MkIssueRef
  ||| The issue's id
  id  : String
  ||| The issue's key (aka slug)
  key : String
  ||| The issue's summary (aka title)
  summary : String

export
IssueRef JiraIssueRef where
  identifier = key
  title = summary

export
Show JiraIssueRef where
  show (MkIssueRef id key summary) = "[\{key}] \{summary}"

export
parseIssueRef : JSON -> Either String JiraIssueRef
parseIssueRef json =
 do issueRef <- object json
    [id, key, fields] <- lookupAll ["id", "key", "fields"] issueRef
    id      <- string id
    key     <- string key
    summary <- ((\[e] => string e) <=< lookupAll ["summary"] <=< object) fields
    pure $ MkIssueRef {
        id
      , key
      , summary
      }

||| Parse a single issue refs from a JSON String
export
parseIssueRefString : String -> Either String JiraIssueRef
parseIssueRefString =
  (mapFst (const "Failed to parse JSON") . parseJSON Virtual) >=> parseIssueRef

||| Parse a list of issues refs from a JSON String
export
parseIssueRefsString : String -> Either String (List JiraIssueRef)
parseIssueRefsString =
  (mapFst (const "Failed to parse JSON") . parseJSON Virtual) >=> array parseIssueRef

export
json : JiraIssueRef -> JSON
json (MkIssueRef id key summary) = JObject
  [ ("id", JString id)
  , ("key", JString key)
  , ("fields", JObject [("summary", JString summary)])
  ]

public export
record JiraIssue where
  constructor MkIssue
  ||| The issue's id
  id  : String
  ||| The issue's key (aka slug)
  key : String
  ||| The issue's summary (aka title)
  summary : String
  ||| The issue's  description
  description : String

export
Show JiraIssue where
  show (MkIssue id key summary description) =
    """
    [\{key}] \{summary}
    \{description}
    """

data JParagraph = Text (List String)

Show JParagraph where
  show (Text strs) = unwords strs

(++) : JParagraph -> JParagraph -> JParagraph
(Text strs1) ++ (Text strs2) = Text (strs1 ++ strs2)

data JADT = P JParagraph | L (List JParagraph)

Show JADT where
  show (P text) = show text
  show (L xs) = unlines $ ("- " ++) . show <$> xs

||| concat consecutive paragraphs
concat : List JADT -> List JADT
concat [] = []
concat (P strs :: []) = [P strs]
concat (P strs1 :: (P strs2 :: xs)) = P (strs1 ++ strs2) :: concat xs
concat (P strs :: (L ys :: xs)) = P strs :: L ys :: concat xs
concat ((L ys) :: xs) = L ys :: concat xs

concat' : List JParagraph -> JParagraph
concat' = foldr (++) (Text [])

getText : List (String, JSON) -> Maybe String
getText els =
  case [| (lookup "type" els, lookup "text" els) |] of
       Just (JString "text", JString str) => Just str
       _ => Nothing

findText : List (String, JSON) -> List String
findText = maybe [] (:: []) . getText

findTextWithin : JSON -> List String
findTextWithin (JObject xs) = trace (show xs) $ findText xs
findTextWithin _ = []

getParagraph : List (String, JSON) -> JParagraph
getParagraph els =
  case [| (lookup "type" els, lookup "content" els) |] of
       Just (JString "paragraph", JArray cs) => Text . join $ findTextWithin <$> cs
       _ => Text $ findText els

getParagraphWithin : JSON -> JParagraph
getParagraphWithin (JObject xs) = getParagraph xs
getParagraphWithin _ = Text []

getListItemWithin : JSON -> JParagraph
getListItemWithin (JObject els) =
  case [| (lookup "type" els, lookup "content" els) |] of
       Just (JString "listItem", JArray cs) => 
         concat' (getParagraphWithin <$> cs)
       _ => Text []
getListItemWithin _ = Text []

getNode : List (String, JSON) -> JADT
getNode els =
  case [| (lookup "type" els, lookup "content" els) |] of
       Just (JString "bulletList", JArray cs) => L $ getListItemWithin <$> cs
       _ => P $ getParagraph els

getNodeWithin : JSON -> JADT
getNodeWithin (JObject xs) = getNode xs
getNodeWithin _ = P $ Text []

getDoc : JSON -> List JADT
getDoc (JObject els) =
  case [| (lookup "type" els, lookup "content" els) |] of
       Just (JString "doc", JArray cs) => getNodeWithin <$> cs
       _ => []
getDoc _ = []

export
parseIssue : JSON -> Either String JiraIssue
parseIssue json =
 do issueRef <- object json
    [id, key, fields] <- lookupAll ["id", "key", "fields"] issueRef
    id      <- string id
    key     <- string key
    (summary, desc) <- ((\[s, d] => string s <&> (, d)) <=< lookupAll ["summary", "description"] <=< object) fields
    let description = unlines $ show <$> getDoc desc
    pure $ MkIssue {
        id
      , key
      , summary
      , description
      }

||| Parse a single issue from a JSON String
export
parseIssueString : String -> Either String JiraIssue
parseIssueString =
  (mapFst (const "Failed to parse JSON") . parseJSON Virtual) >=> parseIssue

