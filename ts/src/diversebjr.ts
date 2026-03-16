/**
 * DiverseBJR: Diversity-aware Balanced Justified Representation
 *
 * A GreedyCC-style two-stage procedure:
 *
 * - Stage 1 greedily selects opinions to satisfy BJR budgets, using a
 *   diversity criterion (fewest ε-neighbors) only for tie-breaking.
 *
 * - Stage 2 fills remaining slots by maximizing a score function f among
 *   eligible (non-ineligible) opinions.
 *
 * After each selection, ε-neighbors of the chosen opinion are marked
 * ineligible only if a greedy feasibility simulator confirms that the
 * remaining BJR budgets can still be satisfied.
 */

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

/** Score function for Stage 2: opinion index -> score */
export type ScoreFn = (opinion: number) => number;

/** Distance function between opinions: (i, j) -> distance in [0, 1] */
export type DistFn = (i: number, j: number) => number;

/**
 * Binary approval matrix with dual indexing for efficient row and column
 * access. Voters and opinions are 0-indexed.
 */
export class ApprovalMatrix {
  /** Number of voters */
  readonly n: number;
  /** Number of opinions */
  readonly m: number;
  /** voter -> set of approved opinions */
  readonly voterApproves: ReadonlyMap<number, ReadonlySet<number>>;
  /** opinion -> set of approving voters */
  readonly opinionApprovedBy: ReadonlyMap<number, ReadonlySet<number>>;

  private constructor(
    n: number,
    m: number,
    voterApproves: Map<number, Set<number>>,
    opinionApprovedBy: Map<number, Set<number>>,
  ) {
    this.n = n;
    this.m = m;
    this.voterApproves = voterApproves;
    this.opinionApprovedBy = opinionApprovedBy;
  }

  /**
   * Build an ApprovalMatrix from dimensions and approval pairs.
   * @param n - number of voters (indexed 0..n-1)
   * @param m - number of opinions (indexed 0..m-1)
   * @param pairs - list of [voter, opinion] approval pairs
   */
  static create(n: number, m: number, pairs: [number, number][]): ApprovalMatrix {
    const voterApproves = new Map<number, Set<number>>();
    const opinionApprovedBy = new Map<number, Set<number>>();

    for (const [v, o] of pairs) {
      if (!voterApproves.has(v)) voterApproves.set(v, new Set());
      voterApproves.get(v)!.add(o);

      if (!opinionApprovedBy.has(o)) opinionApprovedBy.set(o, new Set());
      opinionApprovedBy.get(o)!.add(v);
    }

    return new ApprovalMatrix(n, m, voterApproves, opinionApprovedBy);
  }
}

// ---------------------------------------------------------------------------
// Set utilities
// ---------------------------------------------------------------------------

function setIntersectionSize(a: ReadonlySet<number>, b: ReadonlySet<number>): number {
  let count = 0;
  const [smaller, larger] = a.size <= b.size ? [a, b] : [b, a];
  for (const x of smaller) {
    if (larger.has(x)) count++;
  }
  return count;
}

function setUnionSize(a: ReadonlySet<number>, b: ReadonlySet<number>): number {
  const larger = a.size >= b.size ? a : b;
  const smaller = a.size >= b.size ? b : a;
  let count = larger.size;
  for (const x of smaller) {
    if (!larger.has(x)) count++;
  }
  return count;
}

function setIntersect(a: ReadonlySet<number>, b: ReadonlySet<number>): Set<number> {
  const result = new Set<number>();
  const [smaller, larger] = a.size <= b.size ? [a, b] : [b, a];
  for (const x of smaller) {
    if (larger.has(x)) result.add(x);
  }
  return result;
}

function setDifference(a: ReadonlySet<number>, b: ReadonlySet<number>): Set<number> {
  const result = new Set<number>();
  for (const x of a) {
    if (!b.has(x)) result.add(x);
  }
  return result;
}

function setUnion(a: ReadonlySet<number>, b: ReadonlySet<number>): Set<number> {
  const result = new Set(a);
  for (const x of b) result.add(x);
  return result;
}

// ---------------------------------------------------------------------------
// Approval helpers
// ---------------------------------------------------------------------------

/** Get the set of voters in `v` who approve opinion `o`. */
function approversIn(am: ApprovalMatrix, v: ReadonlySet<number>, o: number): Set<number> {
  const allApprovers = am.opinionApprovedBy.get(o);
  if (!allApprovers) return new Set();
  return setIntersect(v, allApprovers);
}

/** Count how many voters in `v` approve opinion `o`. */
export function approvalCount(am: ApprovalMatrix, v: ReadonlySet<number>, o: number): number {
  const allApprovers = am.opinionApprovedBy.get(o);
  if (!allApprovers) return 0;
  return setIntersectionSize(v, allApprovers);
}

/** Total approval for an opinion across all voters. */
export function totalApproval(am: ApprovalMatrix, o: number): number {
  return am.opinionApprovedBy.get(o)?.size ?? 0;
}

// ---------------------------------------------------------------------------
// Distance functions
// ---------------------------------------------------------------------------

/**
 * Jaccard distance between the approval vectors of two opinions.
 * d(i,j) = 1 - |approvers(i) ∩ approvers(j)| / |approvers(i) ∪ approvers(j)|
 */
export function jaccardDist(am: ApprovalMatrix): DistFn {
  return (i: number, j: number): number => {
    const ai = am.opinionApprovedBy.get(i) ?? new Set<number>();
    const aj = am.opinionApprovedBy.get(j) ?? new Set<number>();
    const unionSz = setUnionSize(ai, aj);
    if (unionSz === 0) return 0;
    const interSz = setIntersectionSize(ai, aj);
    return 1 - interSz / unionSz;
  };
}

/**
 * Normalized Hamming distance between approval vectors.
 * d(i,j) = |symmetric_difference| / n
 */
export function hammingDist(am: ApprovalMatrix): DistFn {
  return (i: number, j: number): number => {
    if (am.n === 0) return 0;
    const ai = am.opinionApprovedBy.get(i) ?? new Set<number>();
    const aj = am.opinionApprovedBy.get(j) ?? new Set<number>();
    const symDiff = setUnionSize(ai, aj) - setIntersectionSize(ai, aj);
    return symDiff / am.n;
  };
}

// ---------------------------------------------------------------------------
// ε-neighbors
// ---------------------------------------------------------------------------

/** For each opinion, compute the set of opinions within distance ε. */
export function computeEpsNeighbors(
  m: number,
  dist: DistFn,
  eps: number,
): Map<number, Set<number>> {
  const nbrs = new Map<number, Set<number>>();
  for (let i = 0; i < m; i++) {
    const neighbors = new Set<number>();
    for (let j = 0; j < m; j++) {
      if (j !== i && dist(i, j) <= eps) {
        neighbors.add(j);
      }
    }
    nbrs.set(i, neighbors);
  }
  return nbrs;
}

function getNeighbors(nbrs: ReadonlyMap<number, ReadonlySet<number>>, o: number): ReadonlySet<number> {
  return nbrs.get(o) ?? new Set();
}

// ---------------------------------------------------------------------------
// BJR budgets
// ---------------------------------------------------------------------------

/**
 * Compute BJR budgets [r_1, ..., r_k] by distributing n across k slots.
 * r_j = floor(n/k) + 1 for j <= n mod k, otherwise r_j = floor(n/k).
 */
export function computeBudgets(n: number, k: number): number[] {
  if (k === 0) return [];
  const q = Math.floor(n / k);
  const remainder = n % k;
  const budgets: number[] = [];
  for (let j = 0; j < k; j++) {
    budgets.push(j < remainder ? q + 1 : q);
  }
  return budgets;
}

// ---------------------------------------------------------------------------
// Algorithm 2: Greedy feasibility simulator
// ---------------------------------------------------------------------------

/**
 * Check whether remaining BJR budgets can be greedily satisfied.
 *
 * Starting from voter set `v` and selected set `w`, the simulator attempts to
 * find, for each remaining budget `r`, an eligible opinion (not in `w` and not
 * in `ineligible`) approved by at least `r` voters in `v`. It greedily picks
 * the one with maximum approval, removes the corresponding voters, and
 * continues.
 */
function greedyFeasible(
  am: ApprovalMatrix,
  v: ReadonlySet<number>,
  remainingBudgets: number[],
  selected: ReadonlySet<number>,
  ineligible: ReadonlySet<number>,
): boolean {
  if (remainingBudgets.length === 0) return true;

  // Work with mutable copies for the simulation
  let simV = new Set(v);
  const simSelected = new Set(selected);

  for (const r of remainingBudgets) {
    // Find eligible candidates meeting the budget threshold
    let bestOp = -1;
    let bestCount = -1;

    for (let o = 0; o < am.m; o++) {
      if (simSelected.has(o) || ineligible.has(o)) continue;
      const count = approvalCount(am, simV, o);
      if (count >= r && count > bestCount) {
        bestCount = count;
        bestOp = o;
      }
    }

    if (bestOp === -1) return false;

    // Simulate selection
    simSelected.add(bestOp);
    const voters = approversIn(am, simV, bestOp);
    let removed = 0;
    for (const u of voters) {
      if (removed >= r) break;
      simV.delete(u);
      removed++;
    }
  }

  return true;
}

// ---------------------------------------------------------------------------
// Algorithm 1: DiverseBJR
// ---------------------------------------------------------------------------

/**
 * Run the DiverseBJR algorithm.
 *
 * @param am - Approval matrix (n voters × m opinions)
 * @param k - Target committee size
 * @param scoreFn - Score function for Stage 2 selection
 * @param eps - Diversity threshold ε
 * @param dist - Distance function between opinions
 * @returns Array of k selected opinion indices
 */
export function diverseBJR(
  am: ApprovalMatrix,
  k: number,
  scoreFn: ScoreFn,
  eps: number,
  dist: DistFn,
): number[] {
  const { n, m } = am;

  // Step 0: precompute ε-neighbors
  const epsNeighbors = computeEpsNeighbors(m, dist, eps);

  // Step 0: compute BJR budgets
  const budgets = computeBudgets(n, k);

  // Initialize
  const allVoters = new Set<number>();
  for (let i = 0; i < n; i++) allVoters.add(i);

  const allOpinions = new Set<number>();
  for (let i = 0; i < m; i++) allOpinions.add(i);

  const result: number[] = [];
  let v = new Set(allVoters);
  const w = new Set<number>();           // selected opinions
  let ineligible = new Set<number>();    // ineligible ε-neighbors

  // Main loop
  for (let t = 0; t < budgets.length; t++) {
    const r = budgets[t]!;

    // Unselected opinions
    const unselected = setDifference(allOpinions, w);

    // Stage 1 candidates: unselected opinions approved by >= r voters in V
    const s1: number[] = [];
    for (const o of unselected) {
      if (approvalCount(am, v, o) >= r) {
        s1.push(o);
      }
    }

    let p: number;

    if (s1.length > 0) {
      // STAGE 1: pick max approval; break ties by fewest ε-neighbors
      p = s1[0]!;
      let bestApproval = approvalCount(am, v, p);
      let bestNeighborCount = getNeighbors(epsNeighbors, p).size;

      for (let i = 1; i < s1.length; i++) {
        const o = s1[i]!;
        const app = approvalCount(am, v, o);
        const nbrCount = getNeighbors(epsNeighbors, o).size;

        if (app > bestApproval || (app === bestApproval && nbrCount < bestNeighborCount)) {
          p = o;
          bestApproval = app;
          bestNeighborCount = nbrCount;
        }
      }
    } else {
      // STAGE 2: pick from eligible opinions maximizing score f
      const eligible = setDifference(unselected, ineligible);
      const candidates = eligible.size > 0 ? [...eligible] : [...unselected]; // fallback

      p = candidates[0]!;
      let bestScore = scoreFn(p);

      for (let i = 1; i < candidates.length; i++) {
        const o = candidates[i]!;
        const s = scoreFn(o);
        if (s > bestScore) {
          p = o;
          bestScore = s;
        }
      }
    }

    // Add p to W
    result.push(p);
    w.add(p);

    // Remove r approving voters from V
    const approvers = approversIn(am, v, p);
    let removed = 0;
    for (const u of approvers) {
      if (removed >= r) break;
      v.delete(u);
      removed++;
    }

    // Try to add ε-neighbors of p to ineligible, guarded by feasibility check
    const neighborsOfP = getNeighbors(epsNeighbors, p);
    if (neighborsOfP.size > 0) {
      const proposedIneligible = setUnion(ineligible, neighborsOfP);
      const remainingBudgets = budgets.slice(t + 1);

      if (greedyFeasible(am, v, remainingBudgets, w, proposedIneligible)) {
        ineligible = proposedIneligible;
      }
    }
  }

  return result;
}
