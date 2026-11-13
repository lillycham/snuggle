{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.List (inits)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import Snuggle
import Snuggle.Sim qualified as Sim
import Snuggle.Time
import Snuggle.Wire
import System.Exit (exitFailure)
import Test.QuickCheck hiding (classify)

-- Three agents only, so that random frames often come from the right sender.
reisen, tewi, snoopy :: AgentId
reisen = AgentId "reisen"
tewi = AgentId "tewi"
snoopy = AgentId "snoopy"

instance Arbitrary AgentId where
  arbitrary = elements [reisen, tewi, snoopy]

instance Arbitrary Offer where
  -- Few offers, so that a random accept often names the offer on the table.
  arbitrary = elements [Offer (0, 0) 1, Offer (1, 1) 2, Offer (2, 0) 3]

-- | Offers with many durations, for the tests about time.
timedOffer :: Gen Offer
timedOffer = Offer (0, 0) <$> choose (1, 50)

instance Arbitrary Frame where
  arbitrary =
    frequency
      [ (3, HugAccept <$> arbitrary)
      , (1, pure HugDecline)
      , (3, HugCounteroffer <$> arbitrary)
      , (1, HugRequest <$> arbitrary)
      , (1, pure EgressWarning)
      ]

instance Arbitrary Envelope where
  arbitrary = Envelope <$> arbitrary <*> arbitrary <*> arbitrary

instance Arbitrary Event where
  arbitrary = frequency [(6, Deliver <$> arbitrary), (3, Dropped <$> arbitrary), (1, pure Timeout)]

-- | A negotiation that has just started.
newtype Start = Start Negotiation
  deriving (Show)

instance Arbitrary Start where
  arbitrary = do
    a <- arbitrary
    b <- arbitrary `suchThat` (/= a)
    Start . Awaiting a b <$> arbitrary

isAcceptDelivery :: Event -> Bool
isAcceptDelivery = \case
  Deliver (Envelope _ _ (HugAccept _)) -> True
  _ -> False

isDropped :: Event -> Bool
isDropped = \case
  Dropped _ -> True
  _ -> False

--------------------------------------------------------------------------------
-- Section 3: negotiation

-- "Agents MUST NOT interpret silence, timeout, or dropped packets as consent."
prop_silenceIsNotConsent :: Start -> [Event] -> Bool
prop_silenceIsNotConsent (Start n) events =
  isNothing (consent (run n (filter (not . isAcceptDelivery) events)))

-- A dropped packet changes nothing at all, an accept included.
prop_droppedPacketsDoNothing :: Start -> [Event] -> Bool
prop_droppedPacketsDoNothing (Start n) events =
  run n events == run n (filter (not . isDropped) events)

-- Consent always has a witness in the trace: the accepter said so, to the
-- proposer, about an offer that was really on the table.
prop_consentHasAWitness :: Start -> [Event] -> Property
prop_consentHasAWitness (Start n) events =
  case consent (run n events) of
    Nothing -> property True
    Just c ->
      cover 3 True "reached consent" $
        Deliver (Envelope (acceptedBy c) (proposedBy c) (HugAccept (agreedOffer c))) `elem` events
          && agreedOffer c `elem` offersOnTheTable
  where
    offersOnTheTable =
      [o | Awaiting _ _ o <- [n]] ++ [o | Deliver (Envelope _ _ (HugCounteroffer o)) <- events]

-- "The initiating agent MUST abort the handshaking phase."
prop_timeoutIsFinal :: Start -> [Event] -> Bool
prop_timeoutIsFinal (Start n) events =
  run (step n Timeout) events == RespectfulDistance TimedOut

-- After a counteroffer, the first responder cannot accept its own offer.
prop_cannotAcceptOwnCounteroffer :: Offer -> Offer -> Bool
prop_cannotAcceptOwnCounteroffer o o' =
  isNothing . consent $
    run
      (Awaiting reisen tewi o)
      [ Deliver (Envelope tewi reisen (HugCounteroffer o'))
      , Deliver (Envelope tewi reisen (HugAccept o'))
      ]

-- An accept is consent to its own terms only. Whatever else arrives, the
-- agreed offer is one that the accepter named.
prop_acceptOfOtherTermsIsNotConsent :: Start -> Offer -> Property
prop_acceptOfOtherTermsIsNotConsent (Start n) other =
  case n of
    Awaiting p d o ->
      cover 30 (other /= o) "the terms differ" $
        fmap agreedOffer (consent (step n (Deliver (Envelope d p (HugAccept other)))))
          === (if other == o then Just o else Nothing)
    _ -> property True

prop_noSelfHug :: AgentId -> Offer -> Bool
prop_noSelfHug a o = isNothing (request a a o)

-- With a clock: whatever arrives at the deadline or after it is too late.
prop_lateFramesAreNotConsent :: Start -> Property
prop_lateFramesAreNotConsent (Start n) =
  forAll (Millis <$> choose (1, 1000)) $ \interval ->
    forAll (listOf ((,) <$> choose (0, 2000) <*> arbitrary)) $ \arrivals ->
      let times = map ((interval +) . Millis) (scanl1 (+) (map fst arrivals))
          end = foldl (\s (t, e) -> receive interval t e s) (open interval 0 n) (zip times (map snd arrivals))
       in isNothing (consent (negotiation end))

--------------------------------------------------------------------------------
-- Section 4: piles

-- | The honest way to get consent in a test: negotiate.
agree :: AgentId -> AgentId -> Offer -> Maybe Consent
agree a b o = do
  n <- request a b o
  consent (step n (Deliver (Envelope b a (HugAccept o))))

anOffer :: Offer
anOffer = Offer (0, 0) 1

pileOf :: [(AgentId, AgentId)] -> Pile
pileOf pairs = foldr (embrace 0) emptyPile (mapMaybe (\(a, b) -> agree a b anOffer) pairs)

sixAgents :: Gen AgentId
sixAgents = AgentId . T.singleton <$> elements "abcdef"

instance Arbitrary Pile where
  arbitrary = pileOf <$> listOf ((,) <$> sixAgents <*> sixAgents)

-- Leaving needs nobody's permission and always works.
prop_egressAlwaysWorks :: Pile -> Property
prop_egressAlwaysWorks pile =
  conjoin
    [ counterexample (show a) (a `Set.notMember` members (egress a pile))
    | a <- Set.toList (members pile)
    ]

prop_egressLeavesOthersAlone :: Pile -> Property
prop_egressLeavesOthersAlone pile =
  conjoin
    [ [l | l@(x, y) <- links pile, x /= a, y /= a] === links (egress a pile)
    | a <- Set.toList (members pile)
    ]

-- The duration is part of the consent: at any time, every link in the pile
-- is covered by a consent whose duration has not ended.
prop_noLinkOutlivesItsConsent :: Property
prop_noLinkOutlivesItsConsent =
  forAll (listOf ((,) <$> choose (0, 30) <*> hug)) $ \steps ->
    forAll (choose (0, 60)) $ \wait ->
      let times = map Millis (scanl1 (+) (map fst steps))
          history = [(t, c) | (t, Just c) <- zip times (map snd steps)]
          now = (if null times then 0 else last times) + Millis wait
          pile = expire now (foldl (\p (t, c) -> embrace t c (expire t p)) emptyPile history)
          covered (a, b) =
            or
              [ t + Millis (fromIntegral (durationMs (agreedOffer c))) > now
              | (t, c) <- history
              , Set.fromList [proposedBy c, acceptedBy c] == Set.fromList [a, b]
              ]
       in cover 30 (not (null (links pile))) "some links are live" $
            counterexample (show pile) (all covered (links pile))
  where
    hug = agree <$> sixAgents <*> sixAgents <*> timedOffer

prop_expiredMeansGone :: Property
prop_expiredMeansGone = forAll timedOffer $ \o ->
  case agree reisen tewi o of
    Nothing -> False
    Just c ->
      let end = Millis (fromIntegral (durationMs o))
          pile = embrace 0 c emptyPile
       in linked reisen tewi (expire (end - 1) pile) && not (linked reisen tewi (expire end pile))

--------------------------------------------------------------------------------
-- Section 6: thermal management

-- Every node at 85% or more warns and gets out.
prop_hotNodesGetOut :: Pile -> Property
prop_hotNodesGetOut pile =
  forAll (traverse (\a -> (,) a <$> thermal) (Set.toList (members pile))) $ \temps ->
    let (warnings, pile') = thermalStep (Map.fromList temps) pile
        hot = [a | (a, t) <- temps, mustWarn t]
     in map fst warnings === hot
          .&&. all ((== EgressWarning) . snd) warnings
          .&&. all (`Set.notMember` members pile') hot
  where
    thermal = Thermal <$> choose (20, 100) <*> pure 100

-- "Surrounding nodes MUST dynamically adjust their layout coordinates within
-- 500 ms." The monitor reports a node exactly when one of its neighbours
-- took longer than that to let go.
prop_monitorCatchesSlowNeighbours :: Pile -> Property
prop_monitorCatchesSlowNeighbours pile =
  not (null (links pile)) ==>
    forAll (elements (Set.toList (members pile))) $ \a ->
      forAll (traverse (\b -> (,) b . Millis <$> reactionTime) (Set.toList (neighbours a pile))) $ \reactions ->
        forAll (Millis <$> choose (0, 10000)) $ \now ->
          let slow = any ((> ventilationLimit) . snd) reactions
              late = lateVentilations (ventilate (Map.fromList reactions) now a pile)
           in cover 20 slow "a neighbour is slow" $
                cover 20 (not slow) "all neighbours are prompt" $
                  map node late === [a | slow]
  where
    reactionTime = frequency [(4, choose (0, 500)), (1, choose (501, 2000))]

prop_ventilationFreesTheNode :: Pile -> Property
prop_ventilationFreesTheNode pile =
  not (null (links pile)) ==>
    forAll (elements (Set.toList (members pile))) $ \a ->
      case last (ventilate Map.empty 0 a pile) of
        (_, Snapshot p) -> a `Set.notMember` members p .&&. links p === links (egress a pile)
        other -> counterexample (show other) False

--------------------------------------------------------------------------------
-- The wire

-- | Envelopes with any names and any numbers, for the codec.
newtype OnTheWire = OnTheWire Envelope
  deriving (Show)

instance Arbitrary OnTheWire where
  arbitrary = OnTheWire <$> (Envelope <$> name <*> name <*> anyFrame)
    where
      name = AgentId . T.pack <$> arbitrary
      offer = Offer <$> arbitrary <*> arbitrary
      anyFrame = oneof [HugRequest <$> offer, HugAccept <$> offer, pure HugDecline, HugCounteroffer <$> offer, pure EgressWarning]

prop_wireRoundTrip :: OnTheWire -> [Word] -> Property
prop_wireRoundTrip (OnTheWire e) junk =
  case encode e of
    Left err -> counterexample (show err) False
    Right bytes -> decode (bytes <> rest) === Right (e, rest)
  where
    rest = BS.pack (map fromIntegral junk)

-- A stream decoder can wait for more bytes: every proper prefix of an
-- envelope is Truncated and nothing else.
prop_prefixIsTruncated :: OnTheWire -> Property
prop_prefixIsTruncated (OnTheWire e) =
  case encode e of
    Left err -> counterexample (show err) False
    Right bytes -> conjoin [decode (BS.pack p) === Left Truncated | p <- init (inits (BS.unpack bytes))]

-- The decoder is total: any bytes give an answer and not an exception.
prop_decodeIsTotal :: [Word] -> Bool
prop_decodeIsTotal ws = case decode (BS.pack (map fromIntegral ws)) of
  Left _ -> True
  Right (e, rest) -> e == e && BS.length rest >= 0

prop_wireCodeAgreesWithRfc :: Frame -> Bool
prop_wireCodeAgreesWithRfc f = maybe True (== wireCode f) (frameCode f)

--------------------------------------------------------------------------------
-- The whole thing at once

simulated :: Word64 -> [(Millis, Sim.Happening)]
simulated = Sim.happenings . Sim.simulate . Sim.defaultConfig

-- In the whole simulation, with loss, delay and a forger, every embrace has
-- an accept that the accepter itself really sent.
prop_simEveryEmbraceHasARealAccept :: Word64 -> Property
prop_simEveryEmbraceHasARealAccept s =
  cover 50 (not (null embraces)) "somebody hugged" $
    conjoin
      [ counterexample (show (t, c)) $
          any (\(t', h) -> t' <= t && h == Sim.Sent (acceptedBy c) (Envelope (acceptedBy c) (proposedBy c) (HugAccept (agreedOffer c)))) story
      | (t, c) <- embraces
      ]
  where
    story = simulated s
    embraces = [(t, c) | (t, Sim.Embraced c _) <- story]

-- Snoopy forges and never asks, so Snoopy never gets a hug.
prop_simTheForgerGetsNothing :: Word64 -> Property
prop_simTheForgerGetsNothing s =
  cover 50 (refused > 0) "a forgery was refused" $
    counterexample (show hugsWithSnoopy) (null hugsWithSnoopy)
  where
    story = simulated s
    refused = length [() | (_, Sim.Forged _ _) <- story]
    hugsWithSnoopy = [c | (_, Sim.Embraced c _) <- story, snoopy `elem` [proposedBy c, acceptedBy c]]

-- If every agent lets go within the limit, the Section 6 monitor is quiet.
prop_simPromptCastIsNeverLate :: Word64 -> Property
prop_simPromptCastIsNeverLate s =
  forAll (vectorOf (length Sim.defaultCast) (Millis <$> choose (0, 500))) $ \reactions ->
    let cfg = (Sim.defaultConfig s) {Sim.cast = zipWith (\p r -> p {Sim.reaction = r}) Sim.defaultCast reactions}
        report = Sim.simulate cfg
        warnings = length [() | (_, Sim.Warned _) <- Sim.happenings report]
     in cover 50 (warnings > 0) "somebody overheated" $ Sim.late report === []

-- Each embrace lasts for the agreed duration and no longer.
prop_simLinksEndOnTime :: Word64 -> Property
prop_simLinksEndOnTime s =
  conjoin
    [ counterexample (show (t, c, end)) (end == t + Millis (fromIntegral (durationMs (agreedOffer c))))
    | (t, Sim.Embraced c end) <- simulated s
    ]
--------------------------------------------------------------------------------

examples :: [(String, Bool)]
examples =
  [ ("no pile", classify emptyPile == NoPile)
  , ("p2p", classify (pileOf [(a, b)]) == PointToPoint)
  , ("p2p is symmetric", pileOf [(a, b)] == pileOf [(b, a)])
  , ("star", classify (pileOf [(a, b), (a, c), (a, d)]) == Star a)
  , ("three in a row is a star", classify (pileOf [(a, b), (b, c)]) == Star b)
  , ("mesh", classify (pileOf [(a, b), (b, c), (a, c)]) == FullMesh)
  , ("puddle", classify (pileOf [(a, b), (b, c), (c, d)]) == CuddlePuddle)
  , ("two pairs are a puddle", classify (pileOf [(a, b), (c, d)]) == CuddlePuddle)
  , ("release one link", links (release b a (pileOf [(a, b), (b, c)])) == [(b, c)])
  , ("85% warns", mustWarn (Thermal 85 100))
  , ("84.9% does not", not (mustWarn (Thermal 84.9 100)))
  , ("one qwen is fine", null (advise (Host 16) qwens (pileOf [(a, c)])))
  , ("two qwens on 16 GB", advise (Host 16) qwens (pileOf [(a, b)]) == [TooManyQwen 2])
  , ("two qwens on 64 GB", null (advise (Host 64) qwens (pileOf [(a, b)])))
  , ("a qwen outside the pile does not count", null (advise (Host 16) qwens (pileOf [(a, c), (c, d)])))
  , ("frame codes", map frameCode [HugAccept o, HugDecline, HugCounteroffer o] == map Just [1, 2, 3])
  , ("frames with no code", all (isNothing . frameCode) [HugRequest o, EgressWarning])
  , ("decline", run (Awaiting a b o) [Deliver (Envelope b a HugDecline)] == RespectfulDistance Declined)
  , ( "counteroffer, then the first proposer accepts"
    , fmap agreedOffer (consent (run (Awaiting a b o) [Deliver (Envelope b a (HugCounteroffer o')), Deliver (Envelope a b (HugAccept o'))]))
        == Just o'
    )
  , ("snoopy cannot accept for tewi", isNothing (consent (run (Awaiting reisen tewi o) [Deliver (Envelope snoopy reisen (HugAccept o))])))
  , ("accept in time", agreedAt 99 /= Nothing)
  , ("accept at the deadline is late", isNothing (agreedAt 100))
  , ("a counteroffer restarts the clock", fmap agreedOffer (counteredThenAcceptedAt 150) == Just o')
  , ("and the new clock runs out too", isNothing (counteredThenAcceptedAt 190))
  , ("settle times out a quiet session", negotiation (settle 100 session) == RespectfulDistance TimedOut)
  , ("settle leaves a young session alone", settle 99 session == session)
  , ( "a slow neighbour is reported once"
    , lateVentilations (ventilate (Map.fromList [(b, 100), (c, 700)]) 1000 a (pileOf [(a, b), (a, c)]))
        == [Late a 1000 1700]
    )
  , ("exactly 500 ms is in time", null (lateVentilations (ventilate (Map.fromList [(b, 500)]) 0 a (pileOf [(a, b)]))))
  , ( "wire bytes of an accept"
    , encode (Envelope a b (HugAccept (Offer (1, -1) 500)))
        == Right (BS.pack [0, 1, 0x61, 0, 1, 0x62, 0x01, 0, 0, 0, 1, 0xFF, 0xFF, 0xFF, 0xFF, 0, 0, 0x01, 0xF4])
    )
  , ( "wire bytes of a request"
    , encode (Envelope a b (HugRequest (Offer (1, -1) 500)))
        == Right (BS.pack [0, 1, 0x61, 0, 1, 0x62, 0x00, 0, 0, 0, 1, 0xFF, 0xFF, 0xFF, 0xFF, 0, 0, 0x01, 0xF4])
    )
  , ("unknown frame code", decode (BS.pack [0, 0, 0, 0, 0x7F]) == Left (UnknownFrame 0x7F))
  , ("bad UTF-8 in a name", decode (BS.pack [0, 1, 0xFF, 0, 0, 0x01]) == Left BadUtf8)
  , ("a name too long for the wire", encode (Envelope long b (HugAccept o)) == Left (NameTooLong long))
  , ("a late accept of an old offer is not an accept of the new offer", isNothing staleAccept)
  , ("an accept of the wrong terms changes nothing", run (Awaiting a b o) [Deliver (Envelope b a (HugAccept o'))] == Awaiting a b o)
  ]
  where
    (a, b, c, d) = (AgentId "a", AgentId "b", AgentId "c", AgentId "d")
    long = AgentId (T.replicate 65536 "z")
    o = Offer (0, 0) 1
    o' = Offer (1, 1) 2
    qwens = Map.fromList [(a, Qwen3_8B), (b, Qwen3_8B), (c, OtherModel "claude")]
    session = open 100 0 (Awaiting a b o)
    -- The first request times out. The proposer asks again with other terms.
    -- Then the accept of the first request arrives.
    staleAccept = consent (negotiation (receive 100 250 (Envelope b a (HugAccept o)) (open 100 200 (Awaiting a b o'))))
    agreedAt t = consent (negotiation (receive 100 t (Envelope b a (HugAccept o)) session))
    counteredThenAcceptedAt t =
      consent . negotiation $
        receive 100 t (Envelope a b (HugAccept o')) (receive 100 90 (Envelope b a (HugCounteroffer o')) session)

main :: IO ()
main = do
  let failed = [name | (name, ok) <- examples, not ok]
  mapM_ (putStrLn . ("FAILED example: " ++)) failed
  putStrLn (show (length examples - length failed) ++ "/" ++ show (length examples) ++ " examples passed")
  results <-
    sequence
      [ check "silence is not consent" prop_silenceIsNotConsent
      , check "dropped packets do nothing" prop_droppedPacketsDoNothing
      , check "consent has a witness" prop_consentHasAWitness
      , check "timeout is final" prop_timeoutIsFinal
      , check "cannot accept own counteroffer" prop_cannotAcceptOwnCounteroffer
      , check "no self hug" prop_noSelfHug
      , check "accept of other terms is not consent" prop_acceptOfOtherTermsIsNotConsent
      , check "late frames are not consent" prop_lateFramesAreNotConsent
      , check "egress always works" prop_egressAlwaysWorks
      , check "egress leaves others alone" prop_egressLeavesOthersAlone
      , check "no link outlives its consent" prop_noLinkOutlivesItsConsent
      , check "expired means gone" prop_expiredMeansGone
      , check "hot nodes get out" prop_hotNodesGetOut
      , check "monitor catches slow neighbours" prop_monitorCatchesSlowNeighbours
      , check "ventilation frees the node" prop_ventilationFreesTheNode
      , check "wire round trip" prop_wireRoundTrip
      , check "prefix is truncated" prop_prefixIsTruncated
      , check "decode is total" prop_decodeIsTotal
      , check "wire code agrees with the RFC" prop_wireCodeAgreesWithRfc
      , checkN 300 "sim: every embrace has a real accept" prop_simEveryEmbraceHasARealAccept
      , checkN 300 "sim: the forger gets nothing" prop_simTheForgerGetsNothing
      , checkN 300 "sim: a prompt cast is never late" prop_simPromptCastIsNeverLate
      , checkN 300 "sim: links end on time" prop_simLinksEndOnTime
      ]
  unless (null failed && and results) exitFailure
  where
    check :: (Testable p) => String -> p -> IO Bool
    check = checkN 2000
    checkN :: (Testable p) => Int -> String -> p -> IO Bool
    checkN n name p = do
      result <- quickCheckWithResult stdArgs {maxSuccess = n, chatty = False} (checkCoverage p)
      putStr (name ++ ": " ++ output result)
      pure (isSuccess result)
