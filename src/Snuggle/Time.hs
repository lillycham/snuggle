-- | The parts of RFC 8842 that need a clock: the timeout interval of
-- Section 3 and the 500 ms ventilation limit of Section 6.
module Snuggle.Time
  ( -- * Negotiation with a deadline
    Session (..)
  , open
  , settle
  , receive

    -- * Ventilation
  , Observation (..)
  , Late (..)
  , ventilationLimit
  , ventilate
  , lateVentilations
  ) where

import Data.List (mapAccumL, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Snuggle

-- | A negotiation and the time at which the proposer stops waiting.
data Session = Session
  { negotiation :: Negotiation
  , deadline :: Millis
  }
  deriving (Eq, Show)

-- | Start the clock: @open interval now@.
open :: Millis -> Millis -> Negotiation -> Session
open interval now n = Session n (now + interval)

-- | Apply the timeout if it is due. An accept that arrives at the deadline
-- is late.
settle :: Millis -> Session -> Session
settle now s
  | now >= deadline s = s {negotiation = step (negotiation s) Timeout}
  | otherwise = s

-- | Deliver a frame at a time. A counteroffer is a new offer with a new
-- proposer, so it starts a new timeout interval.
receive :: Millis -> Millis -> Envelope -> Session -> Session
receive interval now envelope s0 =
  case (negotiation s, n') of
    (Awaiting {}, Awaiting {}) | n' /= negotiation s -> Session n' (now + interval)
    _ -> s {negotiation = n'}
  where
    s = settle now s0
    n' = step (negotiation s) (Deliver envelope)

-- | What an observer of a pile can see.
data Observation
  = -- | A node broadcast EGRESS_WARNING.
    Warning AgentId
  | Snapshot Pile
  deriving (Eq, Show)

-- | A node that warned and was not free in time.
data Late = Late
  { node :: AgentId
  , warnedAt :: Millis
  , seenAt :: Millis
  }
  deriving (Eq, Show)

-- | "Within 500 ms."
ventilationLimit :: Millis
ventilationLimit = 500

-- | The trace of one egress: the node warns at the given time, and each
-- neighbour lets go after its own reaction time (0 if the map has none).
ventilate :: Map AgentId Millis -> Millis -> AgentId -> Pile -> [(Millis, Observation)]
ventilate reaction now a pile = (now, Warning a) : snd (mapAccumL letGo pile slowestLast)
  where
    slowestLast = sortOn fst [(Map.findWithDefault 0 b reaction, b) | b <- Set.toList (neighbours a pile)]
    letGo p (delay, b) = let p' = release a b p in (p', (now + delay, Snapshot p'))

-- | A monitor for the Section 6 MUST. It reads a trace in time order and
-- reports each warned node that was not seen free within the limit. It can
-- judge only what the trace shows: a warning with no later snapshot is not
-- reported.
lateVentilations :: [(Millis, Observation)] -> [Late]
lateVentilations = concat . snd . mapAccumL observe Map.empty
  where
    observe pending (t, Warning a) = (Map.insertWith (\_ old -> old) a t pending, [])
    observe pending (t, Snapshot pile) =
      (Map.difference pending (Map.union free late), [Late a t0 t | (a, t0) <- Map.toList late])
      where
        late = Map.filter (\t0 -> t - t0 > ventilationLimit) pending
        free = Map.filterWithKey (\a _ -> a `Set.notMember` members pile) pending
