# snuggle

A reference implementation of RFC 8842, "Specifications for Multi-Node
Co-Location and High-Density Embrace Topologies" (the Snuggle Protocol), in
Haskell.

It is a pure model. It opens no sockets and hugs nobody. It says what a
correct implementation must do, and its tests check that.

## The idea

`Consent` is an abstract type. Only `step` makes one, and only when a
`HUG_ACCEPT` arrives from the agent who did not propose the offer.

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

## Not implemented

- Section 7, signed certificates. `step` ignores frames from the wrong
  sender, and that is all.
- Dynamic weight-distribution metrics for a Distributed Cuddle Puddle.

## Build and test

```bash
nix flake check -L
```

```bash
nix develop -c cabal test
```
