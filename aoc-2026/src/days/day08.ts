import { readFileSync } from "fs";

import _ from "lodash";
import { words } from "lodash";

type Input = {
    seed: string;
    start: number;
    length: number;
};

const parseInput = (inp: string): Input => {
    const lines = inp.split("\n");
    const seed = words(lines[0])[1];
    const start = Number(words(lines[1])[2]);
    const length = Number(words(lines[2])[2]);
    return { seed, start, length };
};

const reverseString = (s: string) => s.split("").reverse().join("");

const runStep = (n: number, pass: string): string => {
    const slice = pass.slice(n - 1, 2 * n - 1);
    return `${pass}${reverseString(slice)}`;
};

const derivePassword = (inp: Input): string => {
    let extended = inp.seed;
    let n = 0;
    const desiredLength = inp.start + inp.length;
    while (extended.length < desiredLength) {
        n++;
        extended = runStep(n, extended);
    }
    return extended.slice(inp.start - 1, inp.start + inp.length - 1);
};

export const day08: Solver = async (input?: string) => {
    const inp = parseInput(input ?? readFileSync("input/day08.txt", "utf-8"));
    
    return {
        part1: derivePassword(inp),
        part2: -1,
    };
};

day08();
