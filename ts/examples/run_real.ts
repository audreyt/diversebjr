import {
  ApprovalMatrix,
  diverseBJR,
  jaccardDist,
  totalApproval,
  computeBudgets,
} from "../src/diversebjr";

// --------------------------------------------------------------------------
// 1. Read and parse comments CSV
// --------------------------------------------------------------------------

const commentsCsv = await Bun.file("../comments_realdata_fixed.csv").text();
const commentLines = commentsCsv.trim().split("\n");

interface CommentRow {
  commentId: number;
  agrees: number;
  disagrees: number;
  votes: number;
  moderated: number;
  commentText: string;
}

function parseCsvLine(line: string): string[] {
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
  return fields;
}

const commentRows: CommentRow[] = [];
for (let i = 1; i < commentLines.length; i++) {
  const fields = parseCsvLine(commentLines[i]!);
  commentRows.push({
    commentId: parseInt(fields[2]!, 10),
    agrees: parseInt(fields[4]!, 10),
    disagrees: parseInt(fields[5]!, 10),
    votes: parseInt(fields[7]!, 10),
    moderated: parseInt(fields[8]!, 10),
    commentText: fields[9] ?? "",
  });
}

// --------------------------------------------------------------------------
// 2. Filter to moderated=1 comments, build commentId -> opinionIdx map
// --------------------------------------------------------------------------

const moderated = commentRows.filter((r) => r.moderated === 1);
const commentIdToOpinionIdx = new Map<number, number>();
for (let i = 0; i < moderated.length; i++) {
  commentIdToOpinionIdx.set(moderated[i]!.commentId, i);
}

console.log(`Total comment rows: ${commentRows.length}`);
console.log(`Moderated (=1) comments: ${moderated.length}`);

// --------------------------------------------------------------------------
// 3. Read and parse participant-votes CSV
// --------------------------------------------------------------------------

const votesCsv = await Bun.file("../participant-votes.csv").text();
const voteLines = votesCsv.trim().split("\n");

// Parse header to get comment-id columns (columns 6 onward are comment-ids 0..355)
const header = parseCsvLine(voteLines[0]!);
const commentColStart = 6; // columns: participant, group-id, n-comments, n-votes, n-agree, n-disagree, then comment-ids
const commentIdColumns: number[] = []; // commentIdColumns[colOffset] = comment-id
for (let c = commentColStart; c < header.length; c++) {
  commentIdColumns.push(parseInt(header[c]!, 10));
}

// --------------------------------------------------------------------------
// 4. Build the real approval matrix
// --------------------------------------------------------------------------

const n = voteLines.length - 1; // 244 voters
const m = moderated.length;
const pairs: [number, number][] = [];

for (let voterIdx = 0; voterIdx < n; voterIdx++) {
  const fields = parseCsvLine(voteLines[voterIdx + 1]!);
  for (let colOffset = 0; colOffset < commentIdColumns.length; colOffset++) {
    const commentId = commentIdColumns[colOffset]!;
    const value = fields[commentColStart + colOffset]?.trim();
    if (value === "1") {
      const opinionIdx = commentIdToOpinionIdx.get(commentId);
      if (opinionIdx !== undefined) {
        pairs.push([voterIdx, opinionIdx]);
      }
    }
  }
}

console.log(`\nMatrix dimensions:`);
console.log(`  n (voters):       ${n}`);
console.log(`  m (opinions):     ${m}`);
console.log(`  total pairs:      ${pairs.length}`);

const am = ApprovalMatrix.create(n, m, pairs);
const dist = jaccardDist(am);
const scoreFn = (o: number) => totalApproval(am, o);

// --------------------------------------------------------------------------
// 5. Run DiverseBJR with k=4 at various eps values
// --------------------------------------------------------------------------

const k = 4;
const epsValues = [0.3, 0.5, 0.7];

console.log(`\nk = ${k}, BJR budgets: [${computeBudgets(n, k).join(", ")}]`);
console.log("=".repeat(80));

// Show top opinions by approval count for context
const topByApproval = moderated
  .map((r, i) => ({ i, approvals: totalApproval(am, i) }))
  .sort((a, b) => b.approvals - a.approvals)
  .slice(0, 8);
console.log("\nTop 8 opinions by real approval count:");
for (const t of topByApproval) {
  const row = moderated[t.i]!;
  console.log(`  opinion #${t.i} (cid=${row.commentId}): ${t.approvals} approvals -- "${row.commentText.slice(0, 90)}"`);
}

for (const eps of epsValues) {
  console.log(`\n${"=".repeat(80)}`);
  console.log(`--- eps = ${eps} ---`);
  const selected = diverseBJR(am, k, scoreFn, eps, dist);

  for (let idx = 0; idx < selected.length; idx++) {
    const opIdx = selected[idx]!;
    const row = moderated[opIdx]!;
    const realApprovals = totalApproval(am, opIdx);
    console.log(
      `  [${idx + 1}] opinion #${opIdx} (comment-id=${row.commentId}, approvals=${realApprovals}, agrees=${row.agrees}, votes=${row.votes})`
    );
    console.log(`      "${row.commentText}"`);
  }

  // Show pairwise distances between selected
  console.log("  Pairwise Jaccard distances among selected:");
  for (let i = 0; i < selected.length; i++) {
    for (let j = i + 1; j < selected.length; j++) {
      console.log(`    d(#${selected[i]}, #${selected[j]}) = ${dist(selected[i]!, selected[j]!).toFixed(4)}`);
    }
  }
}
