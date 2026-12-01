import { readFileSync } from "node:fs";

const raw = readFileSync("2026/1.txt", "utf-8");
const parsed = raw.trim().split("\n").map(Number);

const frequencies = new Map();

for (const num of parsed) frequencies.set(num, (frequencies.get(num) ?? 0) + 1);

const arr = Array.from(frequencies.entries());

const mostCommon = arr.toSorted(([_, a], [__, b]) => b - a).slice(0, 3);
const answer1 = mostCommon.map(([id, _]) => id).reduce((arr, id) => arr * id);
console.log(answer1);

const leastCommon = arr.toSorted(([_, a], [__, b]) => a - b).slice(0, 3);
const answer2 = leastCommon.map(([id, _]) => id).reduce((arr, id) => arr * id);
console.log(answer2);
