import { describe, it, expect } from "bun:test";

import { day01 } from "../day01";

describe("day 01", () => {
    const testCase = [
        57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76,
    ]
        .map(String)
        .join("\n");

    it("part 1", async () => {
        const res = await day01(testCase);
        expect(res.part1).toEqual(186276);
    });

    it("part 2", async () => {
        const res = await day01(testCase);
        expect(res.part2).toEqual(193050);
    });
});
