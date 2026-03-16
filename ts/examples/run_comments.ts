import {
  ApprovalMatrix,
  diverseBJR,
  jaccardDist,
  totalApproval,
  computeBudgets,
} from "../src/diversebjr";

// --------------------------------------------------------------------------
// 1. Read and parse CSV
// --------------------------------------------------------------------------

const csvText = await Bun.file("../comments_realdata_fixed.csv").text();
const lines = csvText.trim().split("\n");

interface Row {
  commentId: number;
  agrees: number;
  disagrees: number;
  votes: number;
  moderated: number;
  commentText: string;
}

const rows: Row[] = [];
for (let i = 1; i < lines.length; i++) {
  const line = lines[i]!;
  // Handle quoted fields: split respecting CSV quoting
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

  rows.push({
    commentId: parseInt(fields[2]!, 10),
    agrees: parseInt(fields[4]!, 10),
    disagrees: parseInt(fields[5]!, 10),
    votes: parseInt(fields[7]!, 10),
    moderated: parseInt(fields[8]!, 10),
    commentText: fields[9]!,
  });
}

// --------------------------------------------------------------------------
// 2. Filter to moderated=1 comments
// --------------------------------------------------------------------------

const moderated = rows.filter((r) => r.moderated === 1);
console.log(`Total rows: ${rows.length}`);
console.log(`Moderated (=1) comments: ${moderated.length}`);

// --------------------------------------------------------------------------
// 3. Build synthetic voter model
// --------------------------------------------------------------------------

// n = max votes across all moderated comments
const n = Math.max(...moderated.map((r) => r.votes));
console.log(`Synthetic voters (n = max votes): ${n}`);

// m = number of moderated comments (opinions)
const m = moderated.length;
console.log(`Opinions (m = moderated comments): ${m}`);

// For each opinion i, synthetic voters 0..(agrees_i - 1) approve it
const pairs: [number, number][] = [];
for (let i = 0; i < m; i++) {
  const agrees = moderated[i]!.agrees;
  for (let v = 0; v < agrees; v++) {
    pairs.push([v, i]);
  }
}
console.log(`Total (voter, opinion) pairs: ${pairs.length}`);

const am = ApprovalMatrix.create(n, m, pairs);
const dist = jaccardDist(am);
const scoreFn = (o: number) => totalApproval(am, o);

// --------------------------------------------------------------------------
// 4. Run DiverseBJR with k=4 at various eps values
// --------------------------------------------------------------------------

const k = 4;
const epsValues = [0.3, 0.5, 0.7];

console.log(`\nk = ${k}, BJR budgets: [${computeBudgets(n, k).join(", ")}]`);
console.log("=".repeat(80));

// Show distances between top-4 highest-approval opinions for context
const topByApproval = moderated
  .map((r, i) => ({ i, agrees: r.agrees }))
  .sort((a, b) => b.agrees - a.agrees)
  .slice(0, 6);
console.log("\nTop 6 opinions by agrees:");
for (const t of topByApproval) {
  console.log(`  opinion #${t.i}: ${t.agrees} agrees -- "${moderated[t.i]!.commentText.slice(0, 80)}..."`);
}
console.log("\nPairwise Jaccard distances between top 6:");
for (let i = 0; i < topByApproval.length; i++) {
  for (let j = i + 1; j < topByApproval.length; j++) {
    const a = topByApproval[i]!.i, b = topByApproval[j]!.i;
    console.log(`  d(#${a}, #${b}) = ${dist(a, b).toFixed(4)}`);
  }
}

for (const eps of epsValues) {
  console.log(`\n--- eps = ${eps} ---`);
  const selected = diverseBJR(am, k, scoreFn, eps, dist);

  for (let idx = 0; idx < selected.length; idx++) {
    const opIdx = selected[idx]!;
    const row = moderated[opIdx]!;
    console.log(
      `  [${idx + 1}] opinion #${opIdx} (comment-id=${row.commentId}, agrees=${row.agrees}, votes=${row.votes})`
    );
    console.log(`      "${row.commentText}"`);
  }

  // Show pairwise distances between selected
  console.log("  Pairwise distances among selected:");
  for (let i = 0; i < selected.length; i++) {
    for (let j = i + 1; j < selected.length; j++) {
      console.log(`    d(#${selected[i]}, #${selected[j]}) = ${dist(selected[i]!, selected[j]!).toFixed(4)}`);
    }
  }
}
