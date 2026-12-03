import { describe, it, expect } from "bun:test";

import { day02 } from "../day02";

describe("day 02", () => {
    const part1TestCases = [
        ["roygbv", 11],
        ["vbgyor", 30],
        ["vvvvvv", 35],
    ] as const;

    it.each(part1TestCases)("part 1", async (inp, expected) => {
        expect((await day02(inp)).part1).toEqual(expected);
    });

    const part2TestCases = [
        ["rybryb", 32],
        ["vrvbvg", 33],
        ["groovyyoyo", 55],
        ["roygbvroygbvroygbv", 103],
    ] as const;

    it.each(part2TestCases)("part 2", async (inp, expected) => {
        expect((await day02(inp)).part2).toEqual(expected);
    });
});
