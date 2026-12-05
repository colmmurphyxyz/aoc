import { readInputLines } from "../utils/input";

const getValue = (char: string): number => {
    switch (char) {
        case "?":
            return -1;
        case "r":
            return 0;
        case "o":
            return 1;
        case "y":
            return 2;
        case "g":
            return 3;
        case "b":
            return 4;
        case "v":
            return 5;
    }
    throw new Error("invalid character");
};

const getShortestInstruction = (barcode: string): number => {
    const barcodeNums = barcode.split("").map(getValue);
    for (let len = 1; len <= barcodeNums.length; len++) {
        const candidate = trySolve(len, barcodeNums);
        if (candidate !== undefined) {
            return candidate.length;
        }
    }
    throw new Error();
};

const trySolve = (len: number, barcode: number[]) => {
    const sol: number[] = Array(len).fill(-1);
    sol[0] = barcode[0];
    for (let i = 1; i < barcode.length; i++) {
        let digit = barcode[i];
        if (digit === -1) {
            continue;
        }
        let m = i % len;
        if (sol[m] === -1) {
            sol[m] = digit;
        } else if (sol[m] !== digit) {
            return undefined;
        }
    }
    return sol;
};

export const day04: Solver = async (input?: string) => {
    const inputLines = input?.split("\n") ?? (await readInputLines("input/day04.txt"));
    const part1 = inputLines.map(getShortestInstruction).reduce((a, b) => a + b, 0);
    const part2 = getShortestInstruction(inputLines.join(""));
    return {
        part1,
        part2,
    };
};
