import { readFileSync } from "fs";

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

const derivePassword2 = (inp: Input): string => {
    let password = "";
    for (let i = inp.start; i <= inp.start + inp.length - 1; i++) {
        const char = getCharacter(inp.seed, i);
        password += char;
    }
    return password;
};

const minimumStepsRequired = (seed: string, requiredLength: number): number => {
    const ls = seed.length;
    if (ls >= requiredLength) {
        return 0;
    }
    if (ls >= requiredLength - 1) {
        return 1;
    }
    // find smallest integer n such that seedLen + n(n+1)/2 is greater than the required length
    // formula below derived using quadratic formula
    const n = Math.ceil((-1 + Math.sqrt(1 - 8 * ls + 8 * requiredLength)) / 2);
    return n;
};

//  cbe cbed d    <- actual
// ccbe cbed   <- also actual
// dc eacbed      <- expected
const getCharacter = (seed: string, idx: number): string => {
    // pretend we're using 1-based indexing. Should make maths easier
    if (idx <= seed.length) {
        return seed.charAt(idx - 1);
    }
    const n = minimumStepsRequired(seed, idx);
    // even * odd always even. division by 2 will always evaluate to an integer
    const lengthBeforeNthRound = seed.length + (n * (n - 1)) / 2;
    // note: j <= n (i think)
    const j = idx - lengthBeforeNthRound; // offset = the desired character's index within the Nth round
    // character at index idx was the j-th character added in the Nth round
    // In the Nth round, we took N characters from the seed, starting at index N
    // so, the character we're interested in was the jth character after the nth character
    // because the string is reversed, some more sums required
    const sourceIndex = 2 * n - j;
    return getCharacter(seed, sourceIndex);
};

export const day08: Solver = async (input?: string) => {
    let inp = parseInput(input ?? readFileSync("input/day08.txt", "utf-8"));

    // seed_length after N iterations = len(seed) + (N(N+1))/2
    const inp2 = {
        ...inp,
        start: inp.start + 100e12,
    };

    return { part1: derivePassword2(inp), part2: derivePassword2(inp2) };
};
