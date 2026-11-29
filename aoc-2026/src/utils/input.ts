import { readFileSync } from "fs";

export const readInputLines = async (fileName: string): Promise<string[]> =>
    readFileSync(fileName, "utf-8").split("\n");
