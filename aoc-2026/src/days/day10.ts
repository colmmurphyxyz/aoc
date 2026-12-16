import { readFileSync } from "fs";

import Queue from "yocto-queue";

import { ArrayGrid, type Grid } from "../utils/grid";

const getAdjacentCoords = <T>(
    grid: Grid<T>,
    rowIdx: number,
    colIdx: number,
): [number, number][] => {
    const coords: [number, number][] = [
        [rowIdx - 1, colIdx],
        [rowIdx, colIdx + 1],
        [rowIdx + 1, colIdx],
        [rowIdx, colIdx - 1],
    ];

    const { height, width } = grid;
    return coords.filter(([row, col]) => {
        return row >= 0 && row < height && col >= 0 && col < width && grid.get(row, col) !== "#";
    });
};

const minDistanceBfs = <T>(grid: Grid<T>, start: [number, number], target: T): number => {
    const queue = new Queue<[number, number, number]>();
    const seen: Map<number, Set<number>> = new Map();
    queue.enqueue([...start, 0]);
    let shortestDistance: number | null = null;
    while (shortestDistance === null && queue.size > 0) {
        const [rowIdx, colIdx, currDist] = queue.dequeue()!;
        if (seen.getOrInsert(rowIdx, new Set()).has(colIdx)) {
            continue;
        }
        if (grid.get(rowIdx, colIdx) === target) {
            shortestDistance = currDist;
            break;
        }
        seen.get(rowIdx)!.add(colIdx);
        const adjacent = getAdjacentCoords(grid, rowIdx, colIdx);
        for (const coords of adjacent) {
            queue.enqueue([...coords, currDist + 1]);
        }
    }

    return shortestDistance!;
};

export const solveRegion = (grid: Grid<string>): number => {
    const starts: [number, number][] = [];
    for (let i = 0; i < grid.height; i++) {
        for (let j = 0; j < grid.width; j++) {
            if (grid.get(i, j) === "@") {
                starts.push([i, j]);
            }
        }
    }

    const minDistances = starts.map((start) => minDistanceBfs(grid, start, "S"));

    return minDistances.reduce((a, b) => a + b, 0);
};

export const day10: Solver = async (input?: string) => {
    const rawRegions =
        input?.split("\n\n").map((s) => s.split("\n")) ??
        readFileSync("input/day10.txt", "utf-8")
            .split("\n\n")
            .map((s) => s.split("\n"));

    const grids = rawRegions.map((xs) => ArrayGrid.fromStringList(xs));

    const distances = [];
    for (const grid of grids) {
        distances.push(solveRegion(grid));
    }

    const minDistanceProduct = distances.reduce((a, b) => a * b, 1);

    return {
        part1: minDistanceProduct,
        part2: -1,
    };
};
