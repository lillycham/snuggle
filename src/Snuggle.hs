{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | A reference implementation of RFC 8842, the Snuggle Protocol (SP).
--
-- The one design idea: 'Consent' is an abstract type. Its constructor is not
-- exported, and the only function that makes one is 'step', on delivery of a
-- HUG_ACCEPT that names the offer, from the agent who did not propose it. 'embrace' needs a
-- 'Consent' to add a link to a 'Pile'. So "silence is not consent" (Section 3)
-- is not a check that somebody can forget: there is no value to pass.
--
-- The duration is part of what was agreed. A link ends when its duration
-- ends ('expire'), and a longer embrace needs a new 'Consent'.
--
-- Leaving is the opposite. 'egress' and 'release' take no 'Consent' and
-- cannot fail.
module Snuggle
  ( -- * Agents and frames (Sections 2 and 3)
    AgentId (..)
  , Millis (..)
  , Offer (..)
  , Frame (..)
  , frameCode
  , Envelope (..)

    -- * Hug negotiation (Section 3)
  , Event (..)
  , Reason (..)
  , Negotiation (..)
  , request
  , step
  , run
  , consent
  , Consent
  , proposedBy
  , acceptedBy
  , agreedOffer

    -- * Piles and topologies (Section 4)
  , Pile
  , emptyPile
  , embrace
  , expire
  , release
  , egress
  , linked
  , links
  , expiry
  , neighbours
  , members
  , Topology (..)
  , classify

    -- * Resource constraints (Section 5)
  , Model (..)
  , Host (..)
  , Advice (..)
  , advise

    -- * Thermal management (Section 6)
  , Thermal (..)
  , mustWarn
  , thermalStep
  ) where

import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word32, Word8)

newtype AgentId = AgentId Text
  deriving (Eq, Ord, Show)

-- | A point in time, or a length of time, in milliseconds.
newtype Millis = Millis Int
  deriving (Eq, Ord, Show, Num)

-- | "Proposed spatial coordinates and duration." The field sizes are the
-- sizes on the wire. A duration cannot be negative.
data Offer = Offer
  { coordinates :: (Int32, Int32)
  , durationMs :: Word32
  }
  deriving (Eq, Ord, Show)

data Frame
  = HugRequest Offer
  | -- | With the offer that it accepts (an erratum to Section 3).
    HugAccept Offer
  | HugDecline
  | HugCounteroffer Offer
  | EgressWarning
  deriving (Eq, Show)

-- | The RFC gives codes to three frames only. HUG_REQUEST and EGRESS_WARNING
-- have none. "Snuggle.Wire" has the codes of the erratum for those two.
frameCode :: Frame -> Maybe Word8
frameCode = \case
  HugAccept _ -> Just 0x01
  HugDecline -> Just 0x02
  HugCounteroffer _ -> Just 0x03
  HugRequest _ -> Nothing
  EgressWarning -> Nothing

data Envelope = Envelope
  { from :: AgentId
  , to :: AgentId
  , frame :: Frame
  }
  deriving (Eq, Show)

-- | What can happen to a negotiation. A dropped packet is an event that the
-- network sees and the agents do not. "Snuggle.Time" makes 'Timeout' from a
-- clock.
data Event
  = Deliver Envelope
  | Dropped Envelope
  | Timeout
  deriving (Eq, Show)

data Reason = Declined | TimedOut
  deriving (Eq, Show)

-- | Proof that one agent proposed an offer and the other agent accepted it.
data Consent = Consent AgentId AgentId Offer
  deriving (Eq, Show)

proposedBy, acceptedBy :: Consent -> AgentId
proposedBy (Consent p _ _) = p
acceptedBy (Consent _ d _) = d

agreedOffer :: Consent -> Offer
agreedOffer (Consent _ _ o) = o

data Negotiation
  = -- | The proposer waits. Only the decider can move things forward.
    Awaiting AgentId AgentId Offer
  | Agreed Consent
  | -- | "Fall back to a respectful distance."
    RespectfulDistance Reason
  deriving (Eq, Show)

-- | Send a HUG_REQUEST. An agent cannot negotiate with itself: Section 4
-- wants "exactly two (2) agents" at the least.
request :: AgentId -> AgentId -> Offer -> Maybe Negotiation
request initiator responder offer
  | initiator == responder = Nothing
  | otherwise = Just (Awaiting initiator responder offer)

step :: Negotiation -> Event -> Negotiation
step n@(Awaiting proposer decider offer) = \case
  Timeout -> RespectfulDistance TimedOut
  Dropped _ -> n
  Deliver (Envelope sender receiver f)
    -- A frame from anybody but the decider is ignored. This is all the
    -- defence against Snoopy-in-the-Middle that a pure function can give.
    | sender /= decider || receiver /= proposer -> n
    | otherwise -> case f of
        -- An accept names its terms. An accept of other terms, such as a
        -- late accept of an offer that timed out, is ignored.
        HugAccept accepted
          | accepted == offer -> Agreed (Consent proposer decider offer)
          | otherwise -> n
        HugDecline -> RespectfulDistance Declined
        -- A counteroffer swaps the roles: its sender now waits, and the
        -- first proposer must accept. A late accept of the old offer comes
        -- from the wrong side and is ignored.
        HugCounteroffer offer' -> Awaiting decider proposer offer'
        HugRequest _ -> n
        EgressWarning -> n
step n = const n

run :: Negotiation -> [Event] -> Negotiation
run = foldl step

consent :: Negotiation -> Maybe Consent
consent = \case
  Agreed c -> Just c
  _ -> Nothing

-- | An embrace graph. Links have no direction. Each link has the time at
-- which its agreed duration ends.
newtype Pile = Pile (Map (AgentId, AgentId) Millis)
  deriving (Eq, Show)

emptyPile :: Pile
emptyPile = Pile Map.empty

edge :: AgentId -> AgentId -> (AgentId, AgentId)
edge a b = (min a b, max a b)

touches :: AgentId -> (AgentId, AgentId) -> Bool
touches a (x, y) = x == a || y == a

-- | The only way to add a link. The link lasts for the agreed duration from
-- the given time. A new consent between the same two agents replaces the
-- old link; it does not add to it.
embrace :: Millis -> Consent -> Pile -> Pile
embrace now (Consent p d offer) (Pile es) =
  Pile (Map.insert (edge p d) (now + Millis (fromIntegral (durationMs offer))) es)

-- | Drop every link whose duration has ended.
expire :: Millis -> Pile -> Pile
expire now (Pile es) = Pile (Map.filter (> now) es)

-- | Let go of one link. No consent, no negotiation, no failure.
release :: AgentId -> AgentId -> Pile -> Pile
release a b (Pile es) = Pile (Map.delete (edge a b) es)

-- | Remove an agent and all its links. No consent, no negotiation, no failure.
egress :: AgentId -> Pile -> Pile
egress a (Pile es) = Pile (Map.filterWithKey (\k _ -> not (touches a k)) es)

linked :: AgentId -> AgentId -> Pile -> Bool
linked a b (Pile es) = Map.member (edge a b) es

links :: Pile -> [(AgentId, AgentId)]
links (Pile es) = Map.keys es

-- | When the link between two agents ends, if they have one.
expiry :: AgentId -> AgentId -> Pile -> Maybe Millis
expiry a b (Pile es) = Map.lookup (edge a b) es

neighbours :: AgentId -> Pile -> Set AgentId
neighbours a (Pile es) =
  Set.fromList [if x == a then y else x | k@(x, y) <- Map.keys es, touches a k]

-- | Pile nodes: agents with one link or more.
members :: Pile -> Set AgentId
members (Pile es) = Set.fromList (concat [[a, b] | (a, b) <- Map.keys es])

data Topology
  = NoPile
  | PointToPoint
  | -- | With the "particularly beloved hub agent".
    Star AgentId
  | FullMesh
  | -- | Distributed Cuddle Puddle: everything else.
    CuddlePuddle
  deriving (Eq, Show)

-- | Two linked agents are also a star and a mesh; the RFC names that P2P.
-- Three agents, all linked, are a mesh and not a star.
classify :: Pile -> Topology
classify pile
  | e == 0 = NoPile
  | e == 1 = PointToPoint
  | e == n * (n - 1) `div` 2 = FullMesh
  | e == n - 1, (hub : _) <- hubs = Star hub
  | otherwise = CuddlePuddle
  where
    e = length (links pile)
    nodes = members pile
    n = Set.size nodes
    hubs = [a | a <- Set.toList nodes, Set.size (neighbours a pile) == n - 1]

data Model = Qwen3_8B | OtherModel Text
  deriving (Eq, Show)

newtype Host = Host {unifiedMemoryGB :: Int}
  deriving (Eq, Show)

-- | Section 5 says SHOULD, so the result is advice and not a refusal.
data Advice = TooManyQwen Int
  deriving (Eq, Show)

advise :: Host -> Map AgentId Model -> Pile -> [Advice]
advise host models pile
  | unifiedMemoryGB host <= 16, qwens > 1 = [TooManyQwen qwens]
  | otherwise = []
  where
    qwens = length [a | a <- Set.toList (members pile), Map.lookup a models == Just Qwen3_8B]

data Thermal = Thermal
  { temperature :: Double
  , tMax :: Double
  }
  deriving (Eq, Show)

-- | "When a node reaches 85% of its thermal threshold."
mustWarn :: Thermal -> Bool
mustWarn t = temperature t >= 0.85 * tMax t

-- | Each hot pile node broadcasts EGRESS_WARNING, and its neighbours let go
-- at once. For neighbours that take time, see 'Snuggle.Time.ventilate'.
thermalStep :: Map AgentId Thermal -> Pile -> ([(AgentId, Frame)], Pile)
thermalStep temps pile = ([(a, EgressWarning) | a <- hot], foldr egress pile hot)
  where
    hot = [a | a <- Set.toList (members pile), maybe False mustWarn (Map.lookup a temps)]
