import { describe, expect, it } from "bun:test";

import { baseNDigitsReversed } from "../numerics";

describe("baseNDigitsReversed", () => {
    it.each([
        [4, [0, 0, 1]],
        [0, [0]],
        [1, [1]],
        [63, [1, 1, 1, 1, 1, 1]],
        [65, [1, 0, 0, 0, 0, 0, 1]],
    ])("%d to base 2", (num, expected) => {
        expect(baseNDigitsReversed(num, 2)).toEqual(expected);
    });

    it.each([
        [7, [0, 1]],
        [0, [0]],
        [1, [1]],
        [1234, [2, 1, 4, 3]],
        [99, [1, 0, 2]],
    ])("%d to base 7", (num, expected) => {
        expect(baseNDigitsReversed(num, 7)).toEqual(expected);
    });
});
