import {
  ApprovalMatrix,
  diverseBJR,
  jaccardDist,
  totalApproval,
  computeBudgets,
  computeEpsNeighbors,
} from "../src/diversebjr";

// 12 voters, 6 opinions arranged in 3 clusters, select k = 3.
//
//        o0 o1 o2 o3 o4 o5
// v0      1  1  .  .  .  .
// v1      1  1  .  .  .  .
// v2      1  1  .  .  .  .
// v3      1  .  .  .  .  .
// v4      .  .  1  1  .  .
// v5      .  .  1  1  .  .
// v6      .  .  1  1  .  .
// v7      .  .  1  .  .  .
// v8      .  .  .  .  1  1
// v9      .  .  .  .  1  1
// v10     .  .  .  .  1  1
// v11     .  .  .  .  1  .

const approvals: [number, number][] = [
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
];

const n = 12;
const m = 6;
const k = 3;
const eps = 0.5;

const am = ApprovalMatrix.create(n, m, approvals);
const dist = jaccardDist(am);
const score = (o: number) => totalApproval(am, o);
const result = diverseBJR(am, k, score, eps, dist);

console.log("DiverseBJR Algorithm");
console.log("=".repeat(50));
console.log();
console.log(`Voters (n):            ${n}`);
console.log(`Opinions (m):          ${m}`);
console.log(`Committee size (k):    ${k}`);
console.log(`Diversity threshold:   ${eps}`);
console.log(`BJR budgets:           [${computeBudgets(n, k).join(", ")}]`);
console.log();

console.log("Approval counts per opinion:");
for (let o = 0; o < m; o++) {
  console.log(`  opinion ${o}: ${totalApproval(am, o)} approvals`);
}
console.log();

console.log("Pairwise Jaccard distances:");
for (let i = 0; i < m; i++) {
  for (let j = i + 1; j < m; j++) {
    console.log(`  d(${i},${j}) = ${dist(i, j).toFixed(3)}`);
  }
}
console.log();

const epsNbrs = computeEpsNeighbors(m, dist, eps);
console.log(`eps-neighbors (eps = ${eps}):`);
for (let o = 0; o < m; o++) {
  console.log(`  opinion ${o}: [${[...(epsNbrs.get(o) ?? [])].sort().join(", ")}]`);
}
console.log();

console.log(`Selected opinions (W): [${result.join(", ")}]`);
console.log();

console.log("Representation check:");
const selectedSet = new Set(result);
for (let v = 0; v < n; v++) {
  const approved = am.voterApproves.get(v) ?? new Set();
  let represented = false;
  for (const o of approved) {
    if (selectedSet.has(o)) { represented = true; break; }
  }
  const approvedList = [...approved].sort();
  console.log(`  voter ${v}: ${represented ? "represented" : "UNREPRESENTED"} (approves [${approvedList.join(", ")}])`);
}
