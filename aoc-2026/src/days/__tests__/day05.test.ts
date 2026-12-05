import { describe, it, expect } from "bun:test";

import { day05 } from "../day05";

describe("day 05", () => {
    const testCase = "[9] [*9] [/2] [1->9] [oct] [bksp]";

    it("part 1", async () => {
        const res = await day05(testCase);
        expect(res.part1).toEqual(4268);
    });

    it("part 2", async () => {
        const res = await day05(testCase);
        expect(res.part2).toEqual(35332647);
    });
});
