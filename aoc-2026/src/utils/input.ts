import { createReadStream, readFileSync } from "fs";
import { createInterface } from "readline";

export const readInputLines = async (fileName: string): Promise<string[]> =>
    readFileSync(fileName, "utf-8").split("\n");

export async function* getLines(filePath: string) {
    const fileStream = createReadStream(filePath);
    const rl = createInterface({
        input: fileStream,
        crlfDelay: Infinity,
    });
    try {
        for await (const line of rl) {
            yield line;
        }
    } finally {
        rl.close();
        fileStream.destroy();
    }
}
