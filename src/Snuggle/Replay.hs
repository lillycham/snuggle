{-# LANGUAGE OverloadedStrings #-}

-- | The data of one simulation run as JSON, for the page in @viz/replay.html@.
module Snuggle.Replay
  ( replayData
  ) where

import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import Snuggle
import Snuggle.Sim

-- | Safe to put in a @script@ element: the text has no @<@.
replayData :: Config -> Report -> Text
replayData cfg report =
  object
    [ ("seed", number (seed cfg))
    , ("runFor", millis (runFor cfg))
    , ("cast", array [agent (name p) | p <- cast cfg])
    , ("events", array (map event (happenings report)))
    ]

event :: (Millis, Happening) -> Text
event (t, h) = object ([("t", millis t), ("text", string (narrate (t, h)))] ++ fields)
  where
    kind k = ("k", string k)
    a x = ("a", agent x)
    b x = ("b", agent x)
    fields = case h of
      Sent realSender e -> [kind "sent", a realSender, b (to e), ("forged", bool (realSender /= from e))]
      Lost _ -> [kind "lost"]
      Forged realSender e -> [kind "forged", a realSender, b (to e)]
      Silent d p -> [kind "silent", a d, b p]
      Embraced c end -> [kind "hug", a (proposedBy c), b (acceptedBy c), ("end", millis end)]
      Distanced p d _ -> [kind "distance", a p, b d]
      Withdrew x y -> [kind "withdrew", a x, b y]
      Expired x y -> [kind "expired", a x, b y]
      Warned x -> [kind "warned", a x]
      LetGo friend hot -> [kind "letgo", a friend, b hot]
      Shape _ -> [kind "shape"]
      Advised _ -> [kind "advice"]

object :: [(Text, Text)] -> Text
object pairs = "{" <> T.intercalate "," [string k <> ":" <> v | (k, v) <- pairs] <> "}"

array :: [Text] -> Text
array xs = "[" <> T.intercalate "," xs <> "]"

number :: (Show n) => n -> Text
number = T.pack . show

millis :: Millis -> Text
millis (Millis ms) = number ms

bool :: Bool -> Text
bool x = if x then "true" else "false"

agent :: AgentId -> Text
agent (AgentId x) = string x

string :: Text -> Text
string s = "\"" <> T.concatMap escape s <> "\""
  where
    escape c
      | c == '"' = "\\\""
      | c == '\\' = "\\\\"
      | c < ' ' || c == '<' || c == '>' || c == '&' = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
      | otherwise = T.singleton c
