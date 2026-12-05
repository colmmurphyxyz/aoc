import { describe, it, expect } from "bun:test";

import { day04 } from "../day04";

describe("day04", () => {
    const part1TestCases = [
        ["rgbrgbrgbr", 3],
        ["?rv", 2],
        ["o??v???y", 5],
        ["??bg?v??", 4],
        ["??b?????", 1],
        ["???", 1],
    ] as const;
    it.each(part1TestCases)('part 1: "%s" -> %d', async (inp, expectedResult) => {
        const res = await day04(inp);
        expect(res.part1).toEqual(expectedResult);
    });

    const part2TestCases = [
        ["rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r", 16],
    ] as const;
    it.each(part2TestCases)('part 2: "%s" -> %d', async (inp, expectedResult) => {
        const res = await day04(inp);
        expect(res.part2).toEqual(expectedResult);
    });
});
