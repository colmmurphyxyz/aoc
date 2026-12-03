import { readFileSync } from "fs";

import { countOccurrences } from "../utils/counter";
import { getOrDefault } from "../utils/map";

const getValue = (char: string): number => {
    switch (char) {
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

const calculateDistanceTravelled = (program: number[]): number => {
    let current = 0;
    let travelled = 0;
    for (const nextChar of program) {
        if (nextChar > current) {
            travelled += nextChar - current;
            current = nextChar;
        } else if (nextChar === current) {
            travelled += 6;
        } else {
            travelled += 6 - current + nextChar;
            current = nextChar;
        }
    }

    return travelled;
};

export const day02: Solver = (input?: string) => {
    const inp = input ?? readFileSync("input/day02.txt", "utf-8");

    const occurences = countOccurrences(inp);
    const rearrangedProgram = [];

    const countR = getOrDefault(occurences, "r", 0);
    rearrangedProgram.push(...Array(countR).fill(0));
    const countV = getOrDefault(occurences, "v", 0);
    rearrangedProgram.push(...Array(countV).fill(5));
    const countB = getOrDefault(occurences, "b", 0);
    rearrangedProgram.push(...Array(countB).fill(4));
    const countG = getOrDefault(occurences, "g", 0);
    rearrangedProgram.push(...Array(countG).fill(3));
    const countY = getOrDefault(occurences, "y", 0);
    rearrangedProgram.push(...Array(countY).fill(2));
    const countO = getOrDefault(occurences, "o", 0);
    rearrangedProgram.push(...Array(countO).fill(1));

    return {
        part1: calculateDistanceTravelled(inp.split("").map(getValue)),
        part2: calculateDistanceTravelled(rearrangedProgram),
    };
};
