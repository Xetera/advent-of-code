import { readFile } from "node:fs/promises";
import path from "node:path";

export async function importInput(source: string): Promise<Buffer> {
  const basename = path.basename(source, ".ts");
  return await readFile(path.join("inputs", `${basename}.txt`));
}
