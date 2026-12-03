import { readFileSync } from "node:fs";

const raw = readFileSync("2026/3.txt", "utf-8");
const rows = raw
  .trim()
  .split("\n")
  .map((l) => l.split(""));

let count = 0;

for (let rowIdx = 0; rowIdx < rows.length - 1; rowIdx++) {
  for (let columnIdx = 0; columnIdx < rows[rowIdx].length - 1; columnIdx++) {
    for (let size = 1; size < rows[rowIdx].length - 1; size++) {
      if (rowIdx + size > rows.length - 1) continue;
      if (
        rows[rowIdx][columnIdx] === "#" &&
        rows[rowIdx][columnIdx + size] === "#" &&
        rows[rowIdx + size][columnIdx] === "#" &&
        rows[rowIdx + size][columnIdx + size] === "#"
      )
        count++;
    }
  }
}

console.log(count);
