import { EOL } from "node:os";
import { importInput } from "./importer.ts";

async function main() {
  const inputStr = await importInput(import.meta.filename);

  const input = inputStr
    .toString()
    .split(EOL)
    .map((r) => Number(r));

  const nums: Map<number, number> = new Map();
  for (const num of input) {
    nums.set(num, nums.getOrInsert(num, 0) + 1);
  }

  const values = [...nums.entries()]
    .toSorted((a, b) => b[1] - a[1])
    .map((e) => e[0]);

  const mult = (acc: number, val: number) => acc * val;
  const one = values.slice(0, 3).reduce(mult, 1);
  console.log(one);

  const two = values.slice(-3).reduce(mult, 1);
  console.log(two);
}
main();
