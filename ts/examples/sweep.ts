import {
  ApprovalMatrix,
  diverseBJR,
  jaccardDist,
  totalApproval,
  computeBudgets,
} from "../src/diversebjr";
import { readFileSync } from "fs";
import { resolve } from "path";

// ---------------------------------------------------------------------------
// Step 0: Parse CSV data
// ---------------------------------------------------------------------------

const baseDir = resolve(import.meta.dir, "../..");

// Parse comments CSV - get moderated comment-ids and their texts
const commentsCsv = readFileSync(resolve(baseDir, "comments_realdata_fixed.csv"), "utf-8");
const commentLines = commentsCsv.trim().split("\n");
const commentHeader = commentLines[0]!.split(",");
const commentIdIdx = commentHeader.indexOf("comment-id");
const moderatedIdx = commentHeader.indexOf("moderated");
const textIdx = commentHeader.indexOf("comment_text");

// Build map: original comment-id -> comment text (only moderated=1)
// Note: the datetime field contains unquoted commas, so we parse carefully.
// Header: timestamp(0),datetime(1),comment-id(2),author-id(3),agrees(4),disagrees(5),passes(6),votes(7),moderated(8),comment_text(9)
// But datetime has commas inside it e.g. "Tue Apr 11 2023 16:26:15 GMT+0000 (Coordinated Universal Time)"
// Strategy: split from the right. comment_text is the last field. Work backward from known structure.
const moderatedComments = new Map<string, string>();
for (let i = 1; i < commentLines.length; i++) {
  const line = commentLines[i]!;
  // The fields after datetime are: comment-id, author-id, agrees, disagrees, passes, votes, moderated, comment_text
  // timestamp has no commas. datetime has commas but is surrounded by other fields.
  // Strategy: find everything after "moderated" field by splitting on commas and counting from both ends.
  // Actually, simpler: timestamp is first field (no commas). Then datetime has commas.
  // Let's find the first comma (end of timestamp), then scan for the pattern of numeric fields.
  // Better: split all commas, timestamp is [0], then we know the last 8 fields are:
  // comment-id, author-id, agrees, disagrees, passes, votes, moderated, comment_text
  // So: everything from the end. But comment_text can also have commas (when quoted).

  // Most reliable: split all, field[0]=timestamp, then the last field(s) = comment_text (possibly with commas in quotes),
  // field[-2]=moderated, etc. Since we need comment-id and moderated primarily:
  // Split by comma, take field[0] as timestamp. The datetime ends just before comment-id.
  // comment-id is always numeric. The datetime never starts with a bare number after its commas.
  // Actually let's just use a regex approach for the known structure.

  // Parse: timestamp, then skip datetime (everything up to the next bare integer field that's a comment-id),
  // then 7 more fixed fields, then comment_text to end.
  //
  // Simpler: split on commas. Field 0 = timestamp (number). Then scan forward from field 1
  // looking for where the sequence of 7 numeric-ish fields starts (comment-id onward).
  const parts = line.split(",");
  // timestamp = parts[0]. datetime has commas, so parts[1..?] are datetime fragments.
  // After datetime: comment-id(int), author-id(int), agrees(int), disagrees(int), passes(int), votes(int), moderated(1/-1), comment_text
  // We know there are exactly 8 fields after datetime. comment_text is everything from field[-1] if no commas,
  // or we need to count from the end.
  // moderated is always "1" or "-1". votes/passes/disagrees/agrees are ints.
  // Let's count backwards: the last 8 fields (from the end of parts array) contain the 8 post-datetime columns.
  // But comment_text could have commas... so that breaks this too if unquoted.
  //
  // Looking at the actual data: comment_text with commas IS quoted. So let's properly parse quoted CSV.
  const fields: string[] = [];
  let current = "";
  let inQuotes = false;
  for (let c = 0; c < line.length; c++) {
    const ch = line[c]!;
    if (ch === '"') {
      inQuotes = !inQuotes;
    } else if (ch === "," && !inQuotes) {
      fields.push(current);
      current = "";
    } else {
      current += ch;
    }
  }
  fields.push(current);

  // Now: fields[0]=timestamp, fields[1..N-8]=datetime parts, fields[N-7]=comment-id, ..., fields[N-1]=comment_text
  // where N = fields.length. But we need to figure out where datetime ends.
  // The key insight: timestamp is numeric, datetime fragments are not all numeric but comment-id IS numeric.
  // Count from end: 8 fields for comment-id..comment_text
  const nf = fields.length;
  // Last 8 post-datetime fields
  const cid = fields[nf - 8]!.trim();   // comment-id
  const mod = fields[nf - 2]!.trim();   // moderated
  const txt = fields[nf - 1]!.trim();   // comment_text

  if (mod !== "1") continue;
  moderatedComments.set(cid, txt);
}

console.log(`Moderated comments: ${moderatedComments.size}`);

// Sorted moderated comment IDs (these become opinion indices 0..m-1)
const moderatedIds = [...moderatedComments.keys()]
  .map((id) => parseInt(id, 10))
  .sort((a, b) => a - b);

const m = moderatedIds.length;
// Map from original comment-id to opinion index
const commentIdToOpinion = new Map<number, number>();
const opinionToCommentId = new Map<number, number>();
for (let j = 0; j < m; j++) {
  commentIdToOpinion.set(moderatedIds[j]!, j);
  opinionToCommentId.set(j, moderatedIds[j]!);
}

// Parse participant-votes CSV
const votesCsv = readFileSync(resolve(baseDir, "participant-votes.csv"), "utf-8");
const voteLines = votesCsv.trim().split("\n");
const voteHeader = voteLines[0]!.split(",");

// Find column indices for each comment-id in the header
// The header has columns: participant, group-id, n-comments, n-votes, n-agree, n-disagree, 0, 1, 2, ...
const headerCommentCols = new Map<number, number>(); // comment-id -> column index
for (let c = 0; c < voteHeader.length; c++) {
  const parsed = parseInt(voteHeader[c]!.trim(), 10);
  if (!isNaN(parsed) && commentIdToOpinion.has(parsed)) {
    headerCommentCols.set(parsed, c);
  }
}

const n = voteLines.length - 1; // 244 voters
console.log(`Voters: ${n}, Moderated opinions: ${m}`);

// Build approval pairs
const pairs: [number, number][] = [];
for (let i = 0; i < n; i++) {
  const fields = voteLines[i + 1]!.split(",");
  for (const [commentId, colIdx] of headerCommentCols) {
    const val = fields[colIdx]?.trim();
    if (val === "1") {
      const opinion = commentIdToOpinion.get(commentId)!;
      pairs.push([i, opinion]);
    }
  }
}

console.log(`Approval pairs: ${pairs.length}`);

// ---------------------------------------------------------------------------
// Step 1: Build ApprovalMatrix
// ---------------------------------------------------------------------------

const am = ApprovalMatrix.create(n, m, pairs);
const dist = jaccardDist(am);
const score = (o: number) => totalApproval(am, o);

// ---------------------------------------------------------------------------
// Step 2: Greedy top-k baseline
// ---------------------------------------------------------------------------

function greedyTopK(am: ApprovalMatrix, k: number): number[] {
  // Sort opinions by total approval descending, take top k
  const opinions: { idx: number; approval: number }[] = [];
  for (let o = 0; o < am.m; o++) {
    opinions.push({ idx: o, approval: totalApproval(am, o) });
  }
  opinions.sort((a, b) => b.approval - a.approval);
  return opinions.slice(0, k).map((o) => o.idx);
}

// ---------------------------------------------------------------------------
// Step 3: Sweep k and eps
// ---------------------------------------------------------------------------

const kValues = [4, 6, 8, 10, 12, 16, 20, 30];
const epsValues = [0.1, 0.3, 0.5, 0.7, 0.9];

type SweepResult = {
  k: number;
  eps: number;
  bjrResult: number[];
  greedyResult: number[];
  overlap: number;
};

const results: SweepResult[] = [];

for (const k of kValues) {
  const greedy = greedyTopK(am, k);
  const greedySet = new Set(greedy);

  for (const eps of epsValues) {
    const bjr = diverseBJR(am, k, score, eps, dist);
    const bjrSet = new Set(bjr);

    // Overlap = |intersection| / k
    let intersectionCount = 0;
    for (const o of bjrSet) {
      if (greedySet.has(o)) intersectionCount++;
    }
    const overlap = intersectionCount / k;

    results.push({ k, eps, bjrResult: bjr, greedyResult: greedy, overlap });
  }
}

// ---------------------------------------------------------------------------
// Step 4: Output
// ---------------------------------------------------------------------------

function commentText(opinion: number): string {
  const cid = opinionToCommentId.get(opinion)!;
  const text = moderatedComments.get(String(cid)) ?? "???";
  // Truncate for display
  return text.length > 80 ? text.slice(0, 77) + "..." : text;
}

function commentLabel(opinion: number): string {
  const cid = opinionToCommentId.get(opinion)!;
  return `c${cid}(${totalApproval(am, opinion)})`;
}

// Print sweep table
console.log();
console.log("=== SWEEP: k vs eps ===");
console.log("(overlap with greedy top-k: 1.00 = identical, lower = diversity changed something)");
console.log();

// Header
const epsHeader = epsValues.map((e) => `eps=${e}`.padStart(8)).join(" ");
console.log(`${"k".padStart(4)} ${epsHeader}`);
console.log("-".repeat(4 + 1 + epsValues.length * 9));

for (const k of kValues) {
  const cells = epsValues.map((eps) => {
    const r = results.find((r) => r.k === k && r.eps === eps)!;
    return r.overlap.toFixed(2).padStart(8);
  });
  console.log(`${String(k).padStart(4)} ${cells.join(" ")}`);
}

// Find crossover points
console.log();
console.log("=== CROSSOVER POINT ===");

// 1. First (k, eps) where BJR diverges from greedy
let firstDivergence: SweepResult | null = null;
for (const k of kValues) {
  for (const eps of epsValues) {
    const r = results.find((r) => r.k === k && r.eps === eps)!;
    if (r.overlap < 1.0) {
      firstDivergence = r;
      break;
    }
  }
  if (firstDivergence) break;
}

if (firstDivergence) {
  console.log(
    `First divergence from greedy: k=${firstDivergence.k}, eps=${firstDivergence.eps} -> overlap=${firstDivergence.overlap.toFixed(2)}`
  );
} else {
  console.log("No divergence found: DiverseBJR always matches greedy top-k");
}

// 2. First k where different eps values produce different results
let firstEpsSensitive: { k: number; results: Map<number, number[]> } | null = null;
for (const k of kValues) {
  const epsResults = new Map<number, number[]>();
  for (const eps of epsValues) {
    const r = results.find((r) => r.k === k && r.eps === eps)!;
    epsResults.set(eps, [...r.bjrResult].sort((a, b) => a - b));
  }

  // Check if any two eps values give different sets
  const sets = [...epsResults.values()];
  let different = false;
  for (let i = 0; i < sets.length && !different; i++) {
    for (let j = i + 1; j < sets.length && !different; j++) {
      if (sets[i]!.length !== sets[j]!.length) {
        different = true;
      } else {
        for (let x = 0; x < sets[i]!.length; x++) {
          if (sets[i]![x] !== sets[j]![x]) {
            different = true;
            break;
          }
        }
      }
    }
  }

  if (different) {
    firstEpsSensitive = { k, results: epsResults };
    break;
  }
}

if (firstEpsSensitive) {
  console.log(`First eps-sensitive result: k=${firstEpsSensitive.k}`);
  for (const [eps, set] of firstEpsSensitive.results) {
    const labels = set.map((o) => commentLabel(o)).join(", ");
    console.log(`  eps=${eps}: [${labels}]`);
  }
} else {
  console.log("No eps-sensitive results found: all eps values produce the same set at every k");
}

// 3. Committee comparison at crossover k
const crossoverK = firstDivergence?.k ?? firstEpsSensitive?.k;
if (crossoverK) {
  console.log();
  console.log(`=== COMMITTEE COMPARISON at k=${crossoverK} ===`);

  const greedy = greedyTopK(am, crossoverK);
  const greedySet = new Set(greedy);

  console.log();
  console.log(`Greedy top-${crossoverK}:`);
  for (const o of greedy) {
    console.log(`  ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
  }

  for (const eps of epsValues) {
    const r = results.find((r) => r.k === crossoverK && r.eps === eps)!;
    const bjrSet = new Set(r.bjrResult);

    const swappedIn = r.bjrResult.filter((o) => !greedySet.has(o));
    const swappedOut = greedy.filter((o) => !bjrSet.has(o));

    if (swappedIn.length > 0 || swappedOut.length > 0) {
      console.log();
      console.log(`DiverseBJR (eps=${eps}, overlap=${r.overlap.toFixed(2)}):`);
      for (const o of r.bjrResult) {
        const tag = greedySet.has(o) ? "  " : ">>"; // >> marks swapped in
        console.log(`  ${tag} ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
      }
      if (swappedOut.length > 0) {
        console.log(`  Swapped OUT from greedy:`);
        for (const o of swappedOut) {
          console.log(`     ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
        }
      }
      if (swappedIn.length > 0) {
        console.log(`  Swapped IN by DiverseBJR:`);
        for (const o of swappedIn) {
          console.log(`     ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
        }
      }
    }
  }
}

// Also show detailed comparison for a broader k to illustrate the effect
const showDetailK = crossoverK && crossoverK < 16 ? 16 : 20;
console.log();
console.log(`=== DETAILED COMPARISON at k=${showDetailK} (for broader view) ===`);

const greedyDetail = greedyTopK(am, showDetailK);
const greedyDetailSet = new Set(greedyDetail);

console.log();
console.log(`Greedy top-${showDetailK}:`);
for (const o of greedyDetail) {
  console.log(`  ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
}

for (const eps of [0.1, 0.5, 0.9]) {
  const r = results.find((r) => r.k === showDetailK && r.eps === eps)!;
  const bjrSet = new Set(r.bjrResult);

  console.log();
  console.log(`DiverseBJR (k=${showDetailK}, eps=${eps}, overlap=${r.overlap.toFixed(2)}):`);
  for (const o of r.bjrResult) {
    const tag = greedyDetailSet.has(o) ? "  " : ">>";
    console.log(`  ${tag} ${commentLabel(o).padEnd(12)} ${commentText(o)}`);
  }

  const swappedOut = greedyDetail.filter((o) => !bjrSet.has(o));
  const swappedIn = r.bjrResult.filter((o) => !greedyDetailSet.has(o));
  if (swappedOut.length > 0) {
    console.log(`  Swapped OUT: ${swappedOut.map(commentLabel).join(", ")}`);
  }
  if (swappedIn.length > 0) {
    console.log(`  Swapped IN:  ${swappedIn.map(commentLabel).join(", ")}`);
  }
}

// Summary: which (k, eps) combos show the most divergence?
console.log();
console.log("=== DIVERGENCE SUMMARY ===");
console.log("(k, eps) pairs sorted by divergence from greedy:");
const divergent = results
  .filter((r) => r.overlap < 1.0)
  .sort((a, b) => a.overlap - b.overlap);

if (divergent.length === 0) {
  console.log("  No divergence detected at any (k, eps).");
} else {
  for (const r of divergent) {
    const swapped = r.k - Math.round(r.overlap * r.k);
    console.log(
      `  k=${String(r.k).padStart(2)}, eps=${r.eps.toFixed(1)} -> overlap=${r.overlap.toFixed(2)} (${swapped} opinion(s) swapped)`
    );
  }
}
