# DiverseBJR

Diversity-aware Balanced Justified Representation for opinion selection in online deliberation.

This repository provides implementations of the DiverseBJR algorithm in **Haskell** (reference) and **TypeScript**, based on:

> Hafid, S., Berriche, M., & Cointet, J.-P. (2025). *Algorithmic Approaches to Opinion Selection for Online Deliberation: A Comparative Study.*

## Algorithm

DiverseBJR selects a committee of *k* opinions from *m* candidates, given *n* voters with binary approval profiles. It combines **Balanced Justified Representation** (BJR) — ensuring proportional representation of voter groups — with **diversity promotion** via epsilon-neighborhoods to avoid selecting near-duplicate opinions.

The algorithm is a two-stage greedy procedure:

1. **Stage 1 (Representation):** Greedily selects opinions meeting BJR budget thresholds, breaking ties by fewest epsilon-neighbors.
2. **Stage 2 (Diversity):** Fills remaining slots by maximizing a score function among eligible (non-ineligible) opinions.

After each selection, epsilon-neighbors of the chosen opinion are marked ineligible *only if* a greedy feasibility check confirms the remaining BJR budgets can still be satisfied.

## Haskell

```bash
cabal build
cabal run diversebjr       # worked example
cabal test                  # unit, QuickCheck, SmallCheck tests
```

### API

```haskell
import DiverseBJR

let am     = mkApprovalMatrix n m approvalPairs  -- [(voter, opinion)]
    dist   = jaccardDist am                       -- or hammingDist am
    score  = \o -> fromIntegral (totalApproval am o)
    result = diverseBJR am k score eps dist        -- [Int]
```

## TypeScript

```bash
cd ts
bun install
bun test                    # unit, property, exhaustive tests
bun run example             # worked example
```

### API

```typescript
import { ApprovalMatrix, diverseBJR, jaccardDist, totalApproval } from "./src/diversebjr";

const am = ApprovalMatrix.create(n, m, pairs);  // [voter, opinion][]
const dist = jaccardDist(am);                    // or hammingDist(am)
const score = (o: number) => totalApproval(am, o);
const result = diverseBJR(am, k, score, eps, dist);  // number[]
```

## Cross-validation

Both implementations produce identical results on the same inputs. The TypeScript test suite includes cross-validation against the Haskell output (test cases I1-I3).

## License

MIT
