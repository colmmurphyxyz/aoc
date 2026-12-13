import { describe, it, expect } from "bun:test";

import { day08 } from "../day08";

describe("day 08", () => {
    const testCase = `Seed: abcde
Password start: 60
Password length: 8`;

    it("part 1", async () => {
        const res = await day08(testCase);
        expect(res.part1).toEqual("dceacbed");
    });

    it("part 2", async () => {
        const res = await day08(testCase);
        expect(res.part2).toEqual("edebcaac");
    });
});
