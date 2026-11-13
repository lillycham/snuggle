{-# LANGUAGE OverloadedStrings #-}

-- | A small world for the Snuggle Protocol: a cast of agents with different
-- habits, a network that loses and delays frames, heat, and one forger.
--
-- The simulation is a pure function of its 'Config'. It uses every other
-- module: frames go through "Snuggle.Wire" as bytes, negotiations run on
-- the clock of "Snuggle.Time", and the monitor of Section 6 reads what
-- happened at the end.
--
-- The network knows who really sent each frame, and it refuses a frame
-- whose envelope names a different sender. This stands in for the signed
-- certificates of Section 7, which are not implemented.
module Snuggle.Sim
  ( Persona (..)
  , Config (..)
  , Happening (..)
  , Report (..)
  , simulate
  , defaultConfig
  , defaultCast
  , narrate
  ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, execState, get, gets, modify', put)
import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import Data.List (partition, sortOn, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Snuggle
import Snuggle.Time
import Snuggle.Wire

-- | How one agent behaves.
data Persona = Persona
  { name :: AgentId
  , model :: Model
  , warmth :: Int
  -- ^ Chance in 1000, each tick, to ask somebody for a hug.
  , accepts :: Int
  -- ^ Percent of offers that it accepts.
  , counters :: Int
  -- ^ Percent of offers that it answers with a counteroffer.
  , ghosts :: Int
  -- ^ Percent of offers that it does not answer at all.
  , reaction :: Millis
  -- ^ How long it takes to let go of a neighbour that warned.
  , limit :: Double
  -- ^ Its thermal threshold.
  , forges :: Bool
  -- ^ It sends HUG_ACCEPT frames in the name of other agents.
  }
  deriving (Eq, Show)

data Config = Config
  { seed :: Word64
  , cast :: [Persona]
  , host :: Host
  , loss :: Int
  -- ^ Percent of frames that the network drops.
  , latency :: (Int, Int)
  -- ^ Least and most delay of a frame, in milliseconds.
  , patience :: Millis
  -- ^ The timeout interval of Section 3.
  , tickLength :: Millis
  , runFor :: Millis
  }
  deriving (Eq, Show)

data Happening
  = -- | The real sender, and the envelope as it was written.
    Sent AgentId Envelope
  | Lost Envelope
  | -- | The network refused a frame from this agent.
    Forged AgentId Envelope
  | -- | The decider gave no answer to the proposer.
    Silent AgentId AgentId
  | -- | With the time at which the link ends.
    Embraced Consent Millis
  | -- | Proposer, decider, and why.
    Distanced AgentId AgentId Reason
  | -- | A hot agent stopped a negotiation with the other agent.
    Withdrew AgentId AgentId
  | Expired AgentId AgentId
  | Warned AgentId
  | -- | The first agent let go of the second, which had warned.
    LetGo AgentId AgentId
  | Shape Topology
  | Advised Advice
  deriving (Eq, Show)

data Report = Report
  { happenings :: [(Millis, Happening)]
  , observations :: [(Millis, Observation)]
  , finalPile :: Pile
  , late :: [Late]
  }
  deriving (Eq, Show)

data World = World
  { rng :: Word64
  , clock :: Millis
  , flights :: [(Millis, AgentId, ByteString)]
  , sessions :: Map (AgentId, AgentId) Session
  , pile :: Pile
  , temps :: Map AgentId Double
  , egressing :: Set AgentId
  , lettingGo :: [(Millis, AgentId, AgentId)]
  , story :: [(Millis, Happening)]
  , seen :: [(Millis, Observation)]
  , shape :: Topology
  , advice :: [Advice]
  }

type Sim = State World

ambient :: Double
ambient = 20

simulate :: Config -> Report
simulate cfg =
  Report
    { happenings = reverse (story end)
    , observations = reverse (seen end)
    , finalPile = pile end
    , late = lateVentilations (reverse (seen end))
    }
  where
    ticks = takeWhile (<= runFor cfg) (iterate (+ tickLength cfg) 0)
    end = execState (mapM_ (tick cfg) ticks) start
    start =
      World
        { rng = seed cfg
        , clock = 0
        , flights = []
        , sessions = Map.empty
        , pile = emptyPile
        , temps = Map.empty
        , egressing = Set.empty
        , lettingGo = []
        , story = []
        , seen = []
        , shape = NoPile
        , advice = []
        }

tick :: Config -> Millis -> Sim ()
tick cfg t = do
  modify' (\w -> w {clock = t})
  expireLinks
  letGo
  deliverDue cfg
  settleAll
  heat cfg
  initiate cfg
  forge cfg
  noticeFree
  noticeShape cfg

--------------------------------------------------------------------------------
-- Small tools

say :: Happening -> Sim ()
say h = modify' (\w -> w {story = (clock w, h) : story w})

observe :: Observation -> Sim ()
observe o = modify' (\w -> w {seen = (clock w, o) : seen w})

-- | SplitMix64. A number from 0 to @n - 1@.
roll :: Int -> Sim Int
roll n = do
  w <- get
  let s = rng w + 0x9e3779b97f4a7c15
      z1 = (s `xor` (s `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
      z3 = z2 `xor` (z2 `shiftR` 31)
  put w {rng = s}
  pure (fromIntegral (z3 `mod` fromIntegral (max 1 n)))

pick :: [a] -> Sim (Maybe a)
pick [] = pure Nothing
pick xs = Just . (xs !!) <$> roll (length xs)

randomOffer :: Sim Offer
randomOffer = do
  x <- roll 10
  y <- roll 10
  d <- roll 6
  pure (Offer (fromIntegral x, fromIntegral y) (fromIntegral (1000 * (d + 1))))

pairKey :: AgentId -> AgentId -> (AgentId, AgentId)
pairKey a b = (min a b, max a b)

persona :: Config -> AgentId -> Maybe Persona
persona cfg a = case [p | p <- cast cfg, name p == a] of
  p : _ -> Just p
  [] -> Nothing

-- | An agent that is leaving, or that is near its limit, wants no new hugs.
tooWarm :: Config -> AgentId -> World -> Bool
tooWarm cfg a w = a `Set.member` egressing w || temperatureOf >= 0.7 * maybe 100 limit (persona cfg a)
  where
    temperatureOf = Map.findWithDefault ambient a (temps w)

--------------------------------------------------------------------------------
-- The network

send :: Config -> AgentId -> Envelope -> Sim ()
send cfg realSender envelope = do
  say (Sent realSender envelope)
  dropped <- (< loss cfg) <$> roll 100
  if dropped
    then say (Lost envelope)
    else case encode envelope of
      Left _ -> pure ()
      Right bytes -> do
        let (least, most) = latency cfg
        delay <- roll (most - least + 1)
        modify' (\w -> w {flights = (clock w + Millis (least + delay), realSender, bytes) : flights w})

deliverDue :: Config -> Sim ()
deliverDue cfg = do
  w <- get
  let (due, later) = partition (\(t, _, _) -> t <= clock w) (flights w)
  put w {flights = later}
  forM_ (sortOn (\(t, _, _) -> t) due) $ \(_, realSender, bytes) ->
    case decode bytes of
      Left _ -> pure ()
      Right (envelope, _)
        | from envelope /= realSender -> say (Forged realSender envelope)
        | otherwise -> deliver cfg envelope

deliver :: Config -> Envelope -> Sim ()
deliver cfg envelope = do
  w <- get
  let key = pairKey (from envelope) (to envelope)
  forM_ (Map.lookup key (sessions w)) $ \s -> do
    let s' = receive (patience cfg) (clock w) envelope s
    conclude key s s'
    case (frame envelope, negotiation s') of
      -- An offer has arrived at the agent who must decide on it.
      (HugRequest _, Awaiting p d o) | p == from envelope, d == to envelope -> reply cfg d p o
      (HugCounteroffer _, Awaiting p d o) | p == from envelope, d == to envelope -> reply cfg d p o
      _ -> pure ()

-- | Store the new state of a session, or end the session and act on it.
conclude :: (AgentId, AgentId) -> Session -> Session -> Sim ()
conclude key old new = case negotiation new of
  Awaiting {} -> modify' (\w -> w {sessions = Map.insert key new (sessions w)})
  Agreed c -> do
    forget
    w <- get
    let p = embrace (clock w) c (pile w)
    put w {pile = p}
    forM_ (expiry (proposedBy c) (acceptedBy c) p) (say . Embraced c)
  RespectfulDistance why -> do
    forget
    case negotiation old of
      Awaiting p d _ -> say (Distanced p d why)
      _ -> pure ()
  where
    forget = modify' (\w -> w {sessions = Map.delete key (sessions w)})

settleAll :: Sim ()
settleAll = do
  w <- get
  forM_ (Map.toList (sessions w)) $ \(key, s) -> conclude key s (settle (clock w) s)

--------------------------------------------------------------------------------
-- What the agents do

reply :: Config -> AgentId -> AgentId -> Offer -> Sim ()
reply cfg decider proposer offer = do
  w <- get
  r <- roll 100
  counter <- randomOffer
  let habits = persona cfg decider
      quiet = maybe 0 ghosts habits
      haggle = quiet + maybe 0 counters habits
      yes = haggle + maybe 0 accepts habits
      answer
        | tooWarm cfg decider w = Just HugDecline
        | r < quiet = Nothing
        | r < haggle = Just (HugCounteroffer counter)
        | r < yes = Just (HugAccept offer)
        | otherwise = Just HugDecline
  case answer of
    Nothing -> say (Silent decider proposer)
    Just f -> send cfg decider (Envelope decider proposer f)

initiate :: Config -> Sim ()
initiate cfg = forM_ (cast cfg) $ \p -> do
  let a = name p
  r <- roll 1000
  other <- pick [name q | q <- cast cfg, name q /= a]
  offer <- randomOffer
  w <- get
  case other >>= \b -> (,) b <$> request a b offer of
    Just (b, n)
      | r < warmth p
      , not (tooWarm cfg a w)
      , not (linked a b (pile w))
      , Map.notMember (pairKey a b) (sessions w) -> do
          put w {sessions = Map.insert (pairKey a b) (open (patience cfg) (clock w) n) (sessions w)}
          send cfg a (Envelope a b (HugRequest offer))
    _ -> pure ()

-- | Snoopy-in-the-Middle: accept an open offer in the name of its decider. Snoopy can read the offer, so the forged accept names it.
forge :: Config -> Sim ()
forge cfg = forM_ [name p | p <- cast cfg, forges p] $ \snoopy -> do
  w <- get
  r <- roll 100
  target <- pick [(p, d, o) | Session (Awaiting p d o) _ <- Map.elems (sessions w), snoopy /= p, snoopy /= d]
  case target of
    Just (p, d, o) | r < 10 -> send cfg snoopy (Envelope d p (HugAccept o))
    _ -> pure ()

--------------------------------------------------------------------------------
-- Time and heat

expireLinks :: Sim ()
expireLinks = do
  w <- get
  let p = expire (clock w) (pile w)
  put w {pile = p}
  forM_ (links (pile w) \\ links p) (\(a, b) -> say (Expired a b))

-- | An agent in the pile warms up with each link it has. An agent with no
-- links cools down.
heat :: Config -> Sim ()
heat cfg = forM_ (cast cfg) $ \p -> do
  w <- get
  let a = name p
      friends = Set.toList (neighbours a (pile w))
      before = Map.findWithDefault ambient a (temps w)
      after
        | null friends = max ambient (before - 1)
        | otherwise = before + 0.5 * fromIntegral (length friends) - 0.3
      open' = [k | k@(x, y) <- Map.keys (sessions w), x == a || y == a]
  put w {temps = Map.insert a after (temps w)}
  when (mustWarn (Thermal after (limit p)) && not (null friends) && a `Set.notMember` egressing w) $ do
    say (Warned a)
    observe (Warning a)
    forM_ open' (\(x, y) -> say (Withdrew a (if x == a then y else x)))
    modify' $ \x ->
      x
        { egressing = Set.insert a (egressing x)
        , lettingGo = [(clock x + maybe 0 reaction (persona cfg b), a, b) | b <- friends] ++ lettingGo x
        , sessions = foldr Map.delete (sessions x) open'
        }

letGo :: Sim ()
letGo = do
  w <- get
  let (due, later) = partition (\(t, _, _) -> t <= clock w) (lettingGo w)
  put w {lettingGo = later}
  forM_ (sortOn (\(t, _, _) -> t) due) $ \(_, hot, friend) -> do
    p <- gets pile
    when (linked hot friend p) $ do
      let p' = release hot friend p
      modify' (\x -> x {pile = p'})
      say (LetGo friend hot)
      observe (Snapshot p')

-- | An agent that warned and now has no links is free. The observer gets a
-- snapshot, because the last link can also end by its duration.
noticeFree :: Sim ()
noticeFree = do
  w <- get
  let free = Set.filter (`Set.notMember` members (pile w)) (egressing w)
  unless (Set.null free) $ do
    put w {egressing = egressing w `Set.difference` free}
    observe (Snapshot (pile w))

noticeShape :: Config -> Sim ()
noticeShape cfg = do
  w <- get
  let shapeNow = classify (pile w)
      adviceNow = advise (host cfg) (Map.fromList [(name p, model p) | p <- cast cfg]) (pile w)
  put w {shape = shapeNow, advice = adviceNow}
  when (shapeNow /= shape w) (say (Shape shapeNow))
  when (adviceNow /= advice w) (mapM_ (say . Advised) adviceNow)

--------------------------------------------------------------------------------
-- A cast

defaultConfig :: Word64 -> Config
defaultConfig s =
  Config
    { seed = s
    , cast = defaultCast
    , host = Host 16
    , loss = 10
    , latency = (20, 300)
    , patience = 1000
    , tickLength = 50
    , runFor = 20000
    }

defaultCast :: [Persona]
defaultCast =
  [ friendly {name = AgentId "reisen", warmth = 25}
  , friendly {name = AgentId "tewi", counters = 50, accepts = 30}
  , friendly {name = AgentId "qwen-a", model = Qwen3_8B, warmth = 30, accepts = 85, limit = 60}
  , friendly {name = AgentId "qwen-b", model = Qwen3_8B, warmth = 30, accepts = 85, limit = 60}
  , friendly {name = AgentId "clover", warmth = 10, ghosts = 30, reaction = 700}
  , friendly {name = AgentId "snoopy", warmth = 0, accepts = 0, counters = 0, ghosts = 100, forges = True}
  ]
  where
    friendly =
      Persona
        { name = AgentId "friend"
        , model = OtherModel "friend-shaped"
        , warmth = 15
        , accepts = 65
        , counters = 10
        , ghosts = 5
        , reaction = 100
        , limit = 100
        , forges = False
        }

--------------------------------------------------------------------------------
-- Telling the story

narrate :: (Millis, Happening) -> Text
narrate (t, h) = "[" <> stamp t <> "] " <> line
  where
    line = case h of
      Sent realSender e
        | realSender == from e -> who (from e) <> " -> " <> who (to e) <> "  " <> frameText (frame e)
        | otherwise ->
            who realSender <> " -> " <> who (to e) <> "  " <> frameText (frame e) <> ", signed \"" <> who (from e) <> "\""
      Lost e -> "    the network drops the " <> frameName (frame e) <> " for " <> who (to e)
      Forged realSender e ->
        "    the network refuses a " <> frameName (frame e) <> " from " <> who realSender <> " in the name of " <> who (from e)
      Silent d p -> who d <> " says nothing to " <> who p
      Embraced c end ->
        "<3  " <> who (proposedBy c) <> " and " <> who (acceptedBy c) <> " embrace until " <> stamp end
      Distanced p d Declined -> who p <> " falls back to a respectful distance from " <> who d
      Distanced p d TimedOut ->
        who p <> " hears no accept from " <> who d <> " in time, and falls back to a respectful distance"
      Withdrew a b -> who a <> " stops its negotiation with " <> who b
      Expired a b -> who a <> " and " <> who b <> " let go: the agreed time has ended"
      Warned a -> "!!  " <> who a <> " is at 85% of its thermal budget and broadcasts EGRESS_WARNING"
      LetGo friend hot -> who friend <> " makes a ventilation vector for " <> who hot
      Shape s -> "    topology: " <> shapeText s
      Advised (TooManyQwen n) ->
        "    advice: " <> T.pack (show n) <> " Qwen3-8B instances are in the pile, and this host has 16 GB"

who :: AgentId -> Text
who (AgentId a) = a

stamp :: Millis -> Text
stamp (Millis ms) = T.justifyRight 2 ' ' (T.pack (show (ms `div` 1000))) <> "." <> T.justifyRight 3 '0' (T.pack (show (ms `mod` 1000))) <> "s"

frameName :: Frame -> Text
frameName = \case
  HugRequest _ -> "HUG_REQUEST"
  HugAccept _ -> "HUG_ACCEPT"
  HugDecline -> "HUG_DECLINE"
  HugCounteroffer _ -> "HUG_COUNTEROFFER"
  EgressWarning -> "EGRESS_WARNING"

frameText :: Frame -> Text
frameText f = case f of
  HugRequest o -> frameName f <> " " <> offerText o
  HugCounteroffer o -> frameName f <> " " <> offerText o
  HugAccept o -> frameName f <> " " <> offerText o
  _ -> frameName f
  where
    offerText (Offer (x, y) d) =
      "at (" <> T.pack (show x) <> "," <> T.pack (show y) <> ") for " <> T.pack (show d) <> " ms"

shapeText :: Topology -> Text
shapeText = \case
  NoPile -> "nobody is in the pile"
  PointToPoint -> "Point-to-Point"
  Star hub -> "Star, with " <> who hub <> " as the particularly beloved hub"
  FullMesh -> "Full Mesh"
  CuddlePuddle -> "Distributed Cuddle Puddle"
