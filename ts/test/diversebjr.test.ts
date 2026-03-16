import { describe, it, expect } from "bun:test";
import {
  ApprovalMatrix,
  diverseBJR,
  jaccardDist,
  hammingDist,
  totalApproval,
  approvalCount,
  computeBudgets,
  computeEpsNeighbors,
  type ScoreFn,
  type DistFn,
} from "../src/diversebjr";

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/** The 12-voter, 6-opinion example. */
function exampleAM(): ApprovalMatrix {
  return ApprovalMatrix.create(12, 6, [
    [0, 0], [0, 1],
    [1, 0], [1, 1],
    [2, 0], [2, 1],
    [3, 0],
    [4, 2], [4, 3],
    [5, 2], [5, 3],
    [6, 2], [6, 3],
    [7, 2],
    [8, 4], [8, 5],
    [9, 4], [9, 5],
    [10, 4], [10, 5],
    [11, 4],
  ]);
}

function exampleScore(am: ApprovalMatrix): ScoreFn {
  return (o: number) => totalApproval(am, o);
}

function exampleDist(am: ApprovalMatrix): DistFn {
  return jaccardDist(am);
}

/** Run diverseBJR with default score/dist. */
function runBJR(am: ApprovalMatrix, k: number, eps: number): number[] {
  return diverseBJR(am, k, exampleScore(am), eps, jaccardDist(am));
}

function unique<T>(arr: T[]): T[] {
  return [...new Set(arr)];
}

function sorted(arr: number[]): number[] {
  return [...arr].sort((a, b) => a - b);
}

function approxEqual(a: number, b: number, tol = 1e-10): boolean {
  return Math.abs(a - b) < tol;
}

/** Generate a random approval matrix. */
function randomAM(
  maxN = 15,
  maxM = 10,
): { am: ApprovalMatrix; n: number; m: number } {
  const n = 1 + Math.floor(Math.random() * maxN);
  const m = 1 + Math.floor(Math.random() * maxM);
  const numPairs = Math.floor(Math.random() * (n * m + 1));
  const pairSet = new Set<string>();
  const pairs: [number, number][] = [];
  for (let i = 0; i < numPairs; i++) {
    const v = Math.floor(Math.random() * n);
    const o = Math.floor(Math.random() * m);
    const key = `${v},${o}`;
    if (!pairSet.has(key)) {
      pairSet.add(key);
      pairs.push([v, o]);
    }
  }
  return { am: ApprovalMatrix.create(n, m, pairs), n, m };
}

/** Enumerate ALL possible approval matrices for n voters, m opinions. */
function allApprovalMatrices(n: number, m: number): ApprovalMatrix[] {
  const allPairs: [number, number][] = [];
  for (let v = 0; v < n; v++) {
    for (let o = 0; o < m; o++) {
      allPairs.push([v, o]);
    }
  }
  // Enumerate all subsets of allPairs (2^(n*m))
  const total = allPairs.length;
  const count = 1 << total;
  const result: ApprovalMatrix[] = [];
  for (let mask = 0; mask < count; mask++) {
    const subset: [number, number][] = [];
    for (let i = 0; i < total; i++) {
      if (mask & (1 << i)) subset.push(allPairs[i]!);
    }
    result.push(ApprovalMatrix.create(n, m, subset));
  }
  return result;
}

// ---------------------------------------------------------------------------
// A. mkApprovalMatrix (ApprovalMatrix.create)
// ---------------------------------------------------------------------------

describe("ApprovalMatrix.create", () => {
  it("A1: empty matrix", () => {
    const am = ApprovalMatrix.create(0, 0, []);
    expect(am.n).toBe(0);
    expect(am.m).toBe(0);
    expect(am.voterApproves.size).toBe(0);
    expect(am.opinionApprovedBy.size).toBe(0);
  });

  it("A2: single approval pair", () => {
    const am = ApprovalMatrix.create(1, 1, [[0, 0]]);
    expect(am.n).toBe(1);
    expect(am.m).toBe(1);
    expect([...(am.voterApproves.get(0) ?? [])]).toEqual([0]);
    expect([...(am.opinionApprovedBy.get(0) ?? [])]).toEqual([0]);
  });

  it("A3: example matrix dimensions and spot-checks", () => {
    const am = exampleAM();
    expect(am.n).toBe(12);
    expect(am.m).toBe(6);
    expect(sorted([...(am.voterApproves.get(0) ?? [])])).toEqual([0, 1]);
    expect(sorted([...(am.opinionApprovedBy.get(0) ?? [])])).toEqual([0, 1, 2, 3]);
    expect(sorted([...(am.opinionApprovedBy.get(4) ?? [])])).toEqual([8, 9, 10, 11]);
  });

  it("A4: duplicate pairs are idempotent", () => {
    const am1 = ApprovalMatrix.create(2, 2, [[0, 0]]);
    const am2 = ApprovalMatrix.create(2, 2, [[0, 0], [0, 0]]);
    expect(am1.voterApproves.get(0)?.size).toBe(1);
    expect(am2.voterApproves.get(0)?.size).toBe(1);
  });
});

// ---------------------------------------------------------------------------
// B. approvalCount & totalApproval
// ---------------------------------------------------------------------------

describe("approvalCount & totalApproval", () => {
  it("B1: totalApproval for known data", () => {
    const am = exampleAM();
    expect(totalApproval(am, 0)).toBe(4);
    expect(totalApproval(am, 1)).toBe(3);
    expect(totalApproval(am, 2)).toBe(4);
    expect(totalApproval(am, 3)).toBe(3);
    expect(totalApproval(am, 4)).toBe(4);
    expect(totalApproval(am, 5)).toBe(3);
  });

  it("B2: totalApproval for non-existent opinion", () => {
    const am = exampleAM();
    expect(totalApproval(am, 99)).toBe(0);
  });

  it("B3: approvalCount with voter subset", () => {
    const am = exampleAM();
    expect(approvalCount(am, new Set([0, 1, 2]), 0)).toBe(3);
    expect(approvalCount(am, new Set([4, 5]), 0)).toBe(0);
  });

  it("B4: approvalCount with empty voter set", () => {
    const am = exampleAM();
    expect(approvalCount(am, new Set(), 0)).toBe(0);
    expect(approvalCount(am, new Set(), 4)).toBe(0);
  });
});

// ---------------------------------------------------------------------------
// C. computeBudgets
// ---------------------------------------------------------------------------

describe("computeBudgets", () => {
  it("C1: 12 / 3 = [4,4,4]", () => expect(computeBudgets(12, 3)).toEqual([4, 4, 4]));
  it("C2: 10 / 3 = [4,3,3]", () => expect(computeBudgets(10, 3)).toEqual([4, 3, 3]));
  it("C3: 0 / 3 = [0,0,0]", () => expect(computeBudgets(0, 3)).toEqual([0, 0, 0]));
  it("C4: 5 / 1 = [5]", () => expect(computeBudgets(5, 1)).toEqual([5]));
  it("C5: 7 / 3 = [3,2,2]", () => expect(computeBudgets(7, 3)).toEqual([3, 2, 2]));
  it("C6: k=0 returns []", () => expect(computeBudgets(10, 0)).toEqual([]));

  it("C7: sum equals n (random)", () => {
    for (let i = 0; i < 200; i++) {
      const n = Math.floor(Math.random() * 101);
      const k = 1 + Math.floor(Math.random() * 50);
      const bs = computeBudgets(n, k);
      const sum = bs.reduce((a, b) => a + b, 0);
      expect(sum).toBe(n);
    }
  });

  it("C8: length equals k (random)", () => {
    for (let i = 0; i < 200; i++) {
      const n = Math.floor(Math.random() * 101);
      const k = 1 + Math.floor(Math.random() * 50);
      expect(computeBudgets(n, k).length).toBe(k);
    }
  });

  it("C9: budgets non-increasing (random)", () => {
    for (let i = 0; i < 200; i++) {
      const n = Math.floor(Math.random() * 101);
      const k = 1 + Math.floor(Math.random() * 50);
      const bs = computeBudgets(n, k);
      for (let j = 1; j < bs.length; j++) {
        expect(bs[j]!).toBeLessThanOrEqual(bs[j - 1]!);
      }
    }
  });

  it("C10: max - min <= 1 (random)", () => {
    for (let i = 0; i < 200; i++) {
      const n = Math.floor(Math.random() * 101);
      const k = 1 + Math.floor(Math.random() * 50);
      const bs = computeBudgets(n, k);
      expect(Math.max(...bs) - Math.min(...bs)).toBeLessThanOrEqual(1);
    }
  });

  // Exhaustive: all (n, k) with n in [0..20], k in [1..10]
  it("C11: exhaustive sum and length for small n, k", () => {
    for (let n = 0; n <= 20; n++) {
      for (let k = 1; k <= 10; k++) {
        const bs = computeBudgets(n, k);
        expect(bs.length).toBe(k);
        expect(bs.reduce((a, b) => a + b, 0)).toBe(n);
        expect(Math.max(...bs) - Math.min(...bs)).toBeLessThanOrEqual(1);
        for (const b of bs) expect(b).toBeGreaterThanOrEqual(0);
      }
    }
  });
});

// ---------------------------------------------------------------------------
// D. Distance functions
// ---------------------------------------------------------------------------

describe("Distance functions", () => {
  describe("Jaccard", () => {
    it("D1: self-distance = 0", () => {
      const am = exampleAM();
      const d = jaccardDist(am);
      expect(approxEqual(d(0, 0), 0)).toBe(true);
    });

    it("D2: disjoint opinions = 1", () => {
      const am = exampleAM();
      const d = jaccardDist(am);
      expect(approxEqual(d(0, 4), 1)).toBe(true);
    });

    it("D3: partial overlap = 0.25", () => {
      const am = exampleAM();
      const d = jaccardDist(am);
      expect(approxEqual(d(0, 1), 0.25)).toBe(true);
    });

    it("D4: both empty = 0", () => {
      const am = ApprovalMatrix.create(5, 2, []);
      const d = jaccardDist(am);
      expect(approxEqual(d(0, 1), 0)).toBe(true);
    });

    it("D5: symmetric (random)", () => {
      for (let t = 0; t < 100; t++) {
        const { am, m } = randomAM();
        const d = jaccardDist(am);
        const i = Math.floor(Math.random() * m);
        const j = Math.floor(Math.random() * m);
        expect(approxEqual(d(i, j), d(j, i))).toBe(true);
      }
    });

    it("D6: in [0, 1] (random)", () => {
      for (let t = 0; t < 100; t++) {
        const { am, m } = randomAM();
        const d = jaccardDist(am);
        const i = Math.floor(Math.random() * m);
        const j = Math.floor(Math.random() * m);
        expect(d(i, j)).toBeGreaterThanOrEqual(-1e-10);
        expect(d(i, j)).toBeLessThanOrEqual(1 + 1e-10);
      }
    });

    it("D7: self-distance = 0 (random)", () => {
      for (let t = 0; t < 100; t++) {
        const { am, m } = randomAM();
        const d = jaccardDist(am);
        const i = Math.floor(Math.random() * m);
        expect(approxEqual(d(i, i), 0)).toBe(true);
      }
    });

    it("D8: exhaustive on all 2x2 matrices", () => {
      for (const am of allApprovalMatrices(2, 2)) {
        const d = jaccardDist(am);
        // symmetry
        expect(approxEqual(d(0, 1), d(1, 0))).toBe(true);
        // self = 0
        expect(approxEqual(d(0, 0), 0)).toBe(true);
        expect(approxEqual(d(1, 1), 0)).toBe(true);
        // range
        expect(d(0, 1)).toBeGreaterThanOrEqual(-1e-10);
        expect(d(0, 1)).toBeLessThanOrEqual(1 + 1e-10);
      }
    });
  });

  describe("Hamming", () => {
    it("D9: self-distance = 0", () => {
      const am = exampleAM();
      const d = hammingDist(am);
      expect(approxEqual(d(0, 0), 0)).toBe(true);
    });

    it("D10: disjoint = 8/12", () => {
      const am = exampleAM();
      const d = hammingDist(am);
      expect(approxEqual(d(0, 4), 8 / 12)).toBe(true);
    });

    it("D11: zero voters = 0", () => {
      const am = ApprovalMatrix.create(0, 2, []);
      const d = hammingDist(am);
      expect(approxEqual(d(0, 1), 0)).toBe(true);
    });

    it("D12: symmetric (random)", () => {
      for (let t = 0; t < 100; t++) {
        const { am, m } = randomAM();
        const d = hammingDist(am);
        const i = Math.floor(Math.random() * m);
        const j = Math.floor(Math.random() * m);
        expect(approxEqual(d(i, j), d(j, i))).toBe(true);
      }
    });

    it("D13: in [0, 1] (random)", () => {
      for (let t = 0; t < 100; t++) {
        const { am, m } = randomAM();
        const d = hammingDist(am);
        const i = Math.floor(Math.random() * m);
        const j = Math.floor(Math.random() * m);
        expect(d(i, j)).toBeGreaterThanOrEqual(-1e-10);
        expect(d(i, j)).toBeLessThanOrEqual(1 + 1e-10);
      }
    });

    it("D14: exhaustive on all 2x2 matrices", () => {
      for (const am of allApprovalMatrices(2, 2)) {
        const d = hammingDist(am);
        expect(approxEqual(d(0, 1), d(1, 0))).toBe(true);
        expect(approxEqual(d(0, 0), 0)).toBe(true);
        expect(approxEqual(d(1, 1), 0)).toBe(true);
        expect(d(0, 1)).toBeGreaterThanOrEqual(-1e-10);
        expect(d(0, 1)).toBeLessThanOrEqual(1 + 1e-10);
      }
    });

    it("D15: triangle inequality on all 3x3 matrices", () => {
      for (const am of allApprovalMatrices(3, 3)) {
        const d = hammingDist(am);
        expect(d(0, 2)).toBeLessThanOrEqual(d(0, 1) + d(1, 2) + 1e-10);
        expect(d(0, 1)).toBeLessThanOrEqual(d(0, 2) + d(2, 1) + 1e-10);
        expect(d(1, 2)).toBeLessThanOrEqual(d(1, 0) + d(0, 2) + 1e-10);
      }
    });
  });
});

// ---------------------------------------------------------------------------
// E. computeEpsNeighbors
// ---------------------------------------------------------------------------

describe("computeEpsNeighbors", () => {
  it("E1: example eps=0.5", () => {
    const am = exampleAM();
    const d = jaccardDist(am);
    const nbrs = computeEpsNeighbors(6, d, 0.5);
    expect(sorted([...(nbrs.get(0) ?? [])])).toEqual([1]);
    expect(sorted([...(nbrs.get(1) ?? [])])).toEqual([0]);
    expect(sorted([...(nbrs.get(2) ?? [])])).toEqual([3]);
    expect(sorted([...(nbrs.get(3) ?? [])])).toEqual([2]);
    expect(sorted([...(nbrs.get(4) ?? [])])).toEqual([5]);
    expect(sorted([...(nbrs.get(5) ?? [])])).toEqual([4]);
  });

  it("E2: eps=0 => only distance-0 neighbors", () => {
    const am = exampleAM();
    const d = jaccardDist(am);
    const nbrs = computeEpsNeighbors(6, d, 0);
    for (let o = 0; o < 6; o++) {
      expect((nbrs.get(o) ?? new Set()).size).toBe(0);
    }
  });

  it("E3: eps=1.0 => all are neighbors", () => {
    const am = exampleAM();
    const d = jaccardDist(am);
    const nbrs = computeEpsNeighbors(6, d, 1.0);
    for (let o = 0; o < 6; o++) {
      const expected = [0, 1, 2, 3, 4, 5].filter((x) => x !== o);
      expect(sorted([...(nbrs.get(o) ?? [])])).toEqual(expected);
    }
  });

  it("E4: no self-neighbors", () => {
    const am = exampleAM();
    const d = jaccardDist(am);
    const nbrs = computeEpsNeighbors(6, d, 0.5);
    for (let o = 0; o < 6; o++) {
      expect(nbrs.get(o)?.has(o) ?? false).toBe(false);
    }
  });

  it("E5: symmetric (random)", () => {
    for (let t = 0; t < 50; t++) {
      const { am, m } = randomAM();
      const d = jaccardDist(am);
      const eps = Math.random();
      const nbrs = computeEpsNeighbors(m, d, eps);
      for (let i = 0; i < m; i++) {
        for (let j = 0; j < m; j++) {
          if (i === j) continue;
          const ij = nbrs.get(i)?.has(j) ?? false;
          const ji = nbrs.get(j)?.has(i) ?? false;
          expect(ij).toBe(ji);
        }
      }
    }
  });

  it("E6: exhaustive symmetry & no-self on all 2x2", () => {
    const epsilons = [0.0, 0.1, 0.25, 0.5, 0.75, 1.0];
    for (const am of allApprovalMatrices(2, 2)) {
      const d = jaccardDist(am);
      for (const eps of epsilons) {
        const nbrs = computeEpsNeighbors(2, d, eps);
        // symmetry
        expect((nbrs.get(0)?.has(1) ?? false)).toBe(nbrs.get(1)?.has(0) ?? false);
        // no self
        expect(nbrs.get(0)?.has(0) ?? false).toBe(false);
        expect(nbrs.get(1)?.has(1) ?? false).toBe(false);
      }
    }
  });
});

// ---------------------------------------------------------------------------
// F. diverseBJR main algorithm
// ---------------------------------------------------------------------------

describe("diverseBJR", () => {
  describe("Unit tests", () => {
    it("F1: example produces exactly k=3 opinions", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 3, exampleScore(am), 0.5, exampleDist(am));
      expect(result.length).toBe(3);
    });

    it("F2: example picks one per cluster", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 3, exampleScore(am), 0.5, exampleDist(am));
      expect(result.some((o) => o === 0 || o === 1)).toBe(true);
      expect(result.some((o) => o === 2 || o === 3)).toBe(true);
      expect(result.some((o) => o === 4 || o === 5)).toBe(true);
    });

    it("F3: no duplicate selections", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 3, exampleScore(am), 0.5, exampleDist(am));
      expect(unique(result).length).toBe(result.length);
    });

    it("F4: k=0 returns empty", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 0, exampleScore(am), 0.5, exampleDist(am));
      expect(result).toEqual([]);
    });

    it("F5: k=m selects all opinions", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 6, exampleScore(am), 0.5, exampleDist(am));
      expect(result.length).toBe(6);
      expect(sorted(result)).toEqual([0, 1, 2, 3, 4, 5]);
    });

    it("F6: single voter, single opinion, k=1", () => {
      const am = ApprovalMatrix.create(1, 1, [[0, 0]]);
      expect(diverseBJR(am, 1, () => 1, 0.5, () => 0)).toEqual([0]);
    });

    it("F7: all voters approve all opinions", () => {
      const pairs: [number, number][] = [];
      for (let v = 0; v < 6; v++) for (let o = 0; o < 4; o++) pairs.push([v, o]);
      const am = ApprovalMatrix.create(6, 4, pairs);
      const result = diverseBJR(am, 2, (o) => o, 0.5, jaccardDist(am));
      expect(result.length).toBe(2);
      expect(result.every((o) => o >= 0 && o < 4)).toBe(true);
      expect(unique(result).length).toBe(result.length);
    });

    it("F8: no voter approves anything", () => {
      const am = ApprovalMatrix.create(5, 4, []);
      const result = diverseBJR(am, 3, (o) => 10 - o, 0.5, () => 1);
      expect(result.length).toBe(3);
      expect(unique(result).length).toBe(result.length);
      expect(sorted(result)).toEqual([0, 1, 2]);
    });

    it("F9: all voters represented in example", () => {
      const am = exampleAM();
      const result = diverseBJR(am, 3, exampleScore(am), 0.5, exampleDist(am));
      const sel = new Set(result);
      for (let v = 0; v < 12; v++) {
        const approved = am.voterApproves.get(v) ?? new Set();
        let represented = false;
        for (const o of approved) {
          if (sel.has(o)) { represented = true; break; }
        }
        expect(represented).toBe(true);
      }
    });
  });

  describe("Random property tests", () => {
    it("F10: output length is always k", () => {
      for (let t = 0; t < 100; t++) {
        const { am } = randomAM();
        const k = 1 + Math.floor(Math.random() * am.m);
        const eps = Math.random();
        expect(runBJR(am, k, eps).length).toBe(k);
      }
    });

    it("F11: all selected in range [0, m)", () => {
      for (let t = 0; t < 100; t++) {
        const { am } = randomAM();
        const k = 1 + Math.floor(Math.random() * am.m);
        const eps = Math.random();
        for (const o of runBJR(am, k, eps)) {
          expect(o).toBeGreaterThanOrEqual(0);
          expect(o).toBeLessThan(am.m);
        }
      }
    });

    it("F12: no duplicates", () => {
      for (let t = 0; t < 100; t++) {
        const { am } = randomAM();
        const k = 1 + Math.floor(Math.random() * am.m);
        const eps = Math.random();
        const result = runBJR(am, k, eps);
        expect(unique(result).length).toBe(result.length);
      }
    });

    it("F13: deterministic", () => {
      for (let t = 0; t < 50; t++) {
        const { am } = randomAM();
        const k = 1 + Math.floor(Math.random() * am.m);
        const eps = Math.random();
        const r1 = runBJR(am, k, eps);
        const r2 = runBJR(am, k, eps);
        expect(r1).toEqual(r2);
      }
    });
  });

  describe("Exhaustive tests", () => {
    it("F14: all 2x2 matrices, k=1..2, multiple eps", () => {
      const matrices = allApprovalMatrices(2, 2);
      const epsilons = [0.0, 0.25, 0.5, 1.0];
      for (const am of matrices) {
        for (const eps of epsilons) {
          for (const k of [1, 2]) {
            const result = runBJR(am, k, eps);
            expect(result.length).toBe(k);
            expect(unique(result).length).toBe(result.length);
            expect(result.every((o) => o >= 0 && o < 2)).toBe(true);
          }
        }
      }
    });

    it("F15: all 3x3 matrices, k=1..3, eps=0.5", () => {
      const matrices = allApprovalMatrices(3, 3);
      for (const am of matrices) {
        for (const k of [1, 2, 3]) {
          const result = runBJR(am, k, 0.5);
          expect(result.length).toBe(k);
          expect(unique(result).length).toBe(result.length);
          expect(result.every((o) => o >= 0 && o < 3)).toBe(true);
        }
      }
    });

    it("F16: all 2x3 matrices, k=1..3", () => {
      const matrices = allApprovalMatrices(2, 3);
      for (const am of matrices) {
        for (const k of [1, 2, 3]) {
          const result = runBJR(am, k, 0.5);
          expect(result.length).toBe(k);
          expect(unique(result).length).toBe(result.length);
          expect(result.every((o) => o >= 0 && o < 3)).toBe(true);
        }
      }
    });

    it("F17: all 3x2 matrices, k=1..2", () => {
      const matrices = allApprovalMatrices(3, 2);
      for (const am of matrices) {
        for (const k of [1, 2]) {
          const result = runBJR(am, k, 0.5);
          expect(result.length).toBe(k);
          expect(unique(result).length).toBe(result.length);
          expect(result.every((o) => o >= 0 && o < 2)).toBe(true);
        }
      }
    });
  });
});

// ---------------------------------------------------------------------------
// G. Stage 2 behavior
// ---------------------------------------------------------------------------

describe("Stage 2 behavior", () => {
  it("G1: score function determines Stage 2 selection", () => {
    const am = ApprovalMatrix.create(3, 4, [
      [0, 0], [1, 0], [2, 0],
      [0, 1],
    ]);
    const score: ScoreFn = (o) => (o === 3 ? 100 : o === 2 ? 50 : 1);
    const result = diverseBJR(am, 3, score, 0.5, jaccardDist(am));
    expect(result).toContain(0);
    expect(result).toContain(3);
    expect(result).toContain(2);
  });

  it("G2: ineligibility blocks eps-neighbor in Stage 2", () => {
    const am = ApprovalMatrix.create(4, 3, [
      [0, 0], [0, 1],
      [1, 0], [1, 1],
      [2, 0], [2, 1],
      [3, 0],
    ]);
    const result = diverseBJR(am, 2, () => 1, 0.3, jaccardDist(am));
    expect(result).toContain(0);
    expect(result.length).toBe(2);
    expect(unique(result).length).toBe(result.length);
  });

  it("G3: fallback when all unselected are ineligible", () => {
    const am = ApprovalMatrix.create(2, 2, [[0, 0], [1, 0], [0, 1], [1, 1]]);
    const result = diverseBJR(am, 2, (o) => o, 0.5, () => 0);
    expect(result.length).toBe(2);
    expect(sorted(result)).toEqual([0, 1]);
  });
});

// ---------------------------------------------------------------------------
// H. Edge cases
// ---------------------------------------------------------------------------

describe("Edge cases", () => {
  it("H1: k=1 picks highest-approval opinion", () => {
    const am = exampleAM();
    const result = diverseBJR(am, 1, exampleScore(am), 0.5, exampleDist(am));
    expect(result.length).toBe(1);
    expect([0, 2, 4]).toContain(result[0]);
  });

  it("H2: large epsilon (all neighbors)", () => {
    const am = exampleAM();
    const result = diverseBJR(am, 3, exampleScore(am), 100, exampleDist(am));
    expect(result.length).toBe(3);
    expect(unique(result).length).toBe(result.length);
    expect(result.every((o) => o >= 0 && o < 6)).toBe(true);
  });

  it("H3: epsilon=0 (no neighbors)", () => {
    const am = exampleAM();
    const result = diverseBJR(am, 3, exampleScore(am), 0, exampleDist(am));
    expect(result.length).toBe(3);
    expect(unique(result).length).toBe(result.length);
  });

  it("H4: all opinions have identical approval sets", () => {
    const pairs: [number, number][] = [];
    for (let v = 0; v < 4; v++) for (let o = 0; o < 3; o++) pairs.push([v, o]);
    const am = ApprovalMatrix.create(4, 3, pairs);
    const result = diverseBJR(am, 2, (o) => o, 0.5, jaccardDist(am));
    expect(result.length).toBe(2);
    expect(unique(result).length).toBe(result.length);
    expect(result.every((o) => o >= 0 && o < 3)).toBe(true);
  });

  it("H5: k = m, all opinions selected", () => {
    const pairs: [number, number][] = [];
    for (let v = 0; v < 10; v++) {
      for (let o = 0; o < 5; o++) {
        if (v % 5 === o) pairs.push([v, o]);
      }
    }
    const am = ApprovalMatrix.create(10, 5, pairs);
    const result = diverseBJR(am, 5, (o) => o, 0.5, jaccardDist(am));
    expect(sorted(result)).toEqual([0, 1, 2, 3, 4]);
  });

  it("H6: single opinion, single voter", () => {
    const am = ApprovalMatrix.create(1, 1, [[0, 0]]);
    expect(diverseBJR(am, 1, () => 1, 0.5, () => 0)).toEqual([0]);
  });

  it("H7: algorithm terminates on random inputs", () => {
    for (let t = 0; t < 100; t++) {
      const { am } = randomAM();
      const k = 1 + Math.floor(Math.random() * am.m);
      const eps = Math.random();
      const result = runBJR(am, k, eps);
      expect(result.length).toBe(k);
    }
  });
});

// ---------------------------------------------------------------------------
// I. Cross-validation with Haskell output
// ---------------------------------------------------------------------------

describe("Cross-validation", () => {
  it("I1: example matches Haskell output [0, 2, 4]", () => {
    const am = exampleAM();
    const result = diverseBJR(am, 3, exampleScore(am), 0.5, exampleDist(am));
    expect(result).toEqual([0, 2, 4]);
  });

  it("I2: Jaccard distances match Haskell", () => {
    const am = exampleAM();
    const d = jaccardDist(am);
    expect(approxEqual(d(0, 1), 0.25)).toBe(true);
    expect(approxEqual(d(0, 2), 1.0)).toBe(true);
    expect(approxEqual(d(2, 3), 0.25)).toBe(true);
    expect(approxEqual(d(4, 5), 0.25)).toBe(true);
    expect(approxEqual(d(0, 4), 1.0)).toBe(true);
  });

  it("I3: budgets match Haskell", () => {
    expect(computeBudgets(12, 3)).toEqual([4, 4, 4]);
    expect(computeBudgets(10, 3)).toEqual([4, 3, 3]);
    expect(computeBudgets(7, 3)).toEqual([3, 2, 2]);
  });
});
