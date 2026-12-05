import { createBoolGrid, type Grid } from "../utils/grid";
import { readInputLines } from "../utils/input";

export const day03: Solver = async (input?: string) => {
    const inputLines = input?.split("\n") ?? (await readInputLines("input/day03.txt"));
    const grid: Grid<boolean> = createBoolGrid(inputLines, "#");
    const height = grid.height;
    const width = grid.width;

    let squares = 0;
    let rotatedSquares = 0;
    for (let row = 0; row < height; row++) {
        for (let col = 0; col < width; col++) {
            if (!grid.get(row, col)) {
                continue;
            }
            for (let i = 1; i < height; i++) {
                for (let j = 0; j < width; j++) {
                    if (
                        grid.getOrElse(row + i + j, col + j - i, null) &&
                        grid.getOrElse(row + i, col + j, null) &&
                        grid.getOrElse(row + j, col - i, null)
                    ) {
                        rotatedSquares++;
                        if (j === 0) {
                            squares++;
                        }
                    }
                }
            }
        }
    }

    return {
        part1: squares,
        part2: rotatedSquares,
    };
};
