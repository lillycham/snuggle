# snuggle

A reference implementation of RFC 8842, "Specifications for Multi-Node
Co-Location and High-Density Embrace Topologies" (the Snuggle Protocol), in
Haskell.

It is a pure model. It opens no sockets and hugs nobody. It says what a
correct implementation must do, and its tests check that.

## The idea

`Consent` is an abstract type. Only `step` makes one, and only when a
`HUG_ACCEPT` that names the offer arrives from the agent who did not
propose it.

```haskell
embrace :: Millis -> Consent -> Pile -> Pile   -- the only way in
egress  :: AgentId -> Pile -> Pile             -- the way out
```

So "silence is not consent" is not a check that an implementation can
forget. Without an accept there is no value to pass. Leaving needs no
consent and cannot fail.

## What is where

| RFC section | Module | What |
|---|---|---|
| 3. Hug Negotiation | `Snuggle` | `request`, `step`, `Consent` |
| 3. Timeout interval | `Snuggle.Time` | `Session`, `open`, `receive`, `settle` |
| 4. Topologies | `Snuggle` | `Pile`, `classify` |
| 5. Resource Constraints | `Snuggle` | `advise` |
| 6. Thermal Management | `Snuggle` | `mustWarn`, `thermalStep` |
| 6. The 500 ms limit | `Snuggle.Time` | `ventilate`, `lateVentilations` |
| (none) | `Snuggle.Wire` | `encode`, `decode` |
| All of them | `Snuggle.Sim` | `simulate`, `narrate` |
| (none) | `Snuggle.Replay` | `replayData`, for `viz/replay.html` |

## Decisions the RFC leaves open

- A counteroffer swaps the roles. Its sender then waits, and the first
  proposer must accept. Nobody can accept their own counteroffer.
- A counteroffer starts a new timeout interval.
- An accept that arrives exactly at the deadline is late.
- The duration is part of the consent. A link ends when its duration ends.
  A new consent between the same two agents replaces the old link.
- Two linked agents are Point-to-Point. Three agents, all linked, are a
  Full Mesh and not a Star.
- Section 5 says SHOULD. Two Qwen3-8B instances on a 16 GB host get advice
  and not a refusal.
- Ventilation in exactly 500 ms is in time.

## Errata

- Section 3 gives no frame code to `HUG_REQUEST`, and Section 6 gives none
  to `EGRESS_WARNING`. The codes are 0x00 and 0x04. The author of the RFC
  accepted this erratum on 2026-11-12. The text of the RFC does not have
  the codes yet.
- The RFC gives no wire layout. The layout in `Snuggle.Wire` is this
  implementation's own.
- `HUG_ACCEPT` did not say which offer it accepts. A proposer times out,
  then asks the same agent again with other terms. A late accept of the
  first offer then accepted the second offer. `HUG_ACCEPT` now carries the
  offer, and an accept of other terms is ignored. The author of the RFC
  accepted this erratum on 2026-11-12.

## Not implemented

- Section 7, signed certificates. `step` ignores frames from the wrong
  sender, and that is all. In the simulation, the network knows the real
  sender of each frame and refuses forgeries.
- Section 4, the inbound connection queue of a Star hub.
- Dynamic weight-distribution metrics for a Distributed Cuddle Puddle.

## The simulation

Six agents, a network that loses 10% of frames, heat, and one forger.
The argument is the seed.

```bash
nix run . -- 8842
```

```
[ 0.050s] qwen-b -> qwen-a  HUG_REQUEST at (2,4) for 2000 ms
[ 0.200s] qwen-a -> qwen-b  HUG_ACCEPT at (2,4) for 2000 ms
[ 0.200s] snoopy -> qwen-b  HUG_ACCEPT at (2,4) for 2000 ms, signed "qwen-a"
[ 0.300s] <3  qwen-b and qwen-a embrace until  2.300s
[ 0.300s]     topology: Point-to-Point
[ 0.300s]     advice: 2 Qwen3-8B instances are in the pile, and this host has 16 GB
[ 0.500s]     the network refuses a HUG_ACCEPT from snoopy in the name of qwen-a
```

The run ends with a count of what happened and a list of Section 6
violations. One agent of the default cast takes 700 ms to let go, so most
runs have some.

The same run as a page that replays it. The page needs no network.

```bash
nix run . -- --html 8842 > replay-8842.html
```

## Build and test

```bash
nix flake check -L
```

```bash
nix develop -c cabal test
```
