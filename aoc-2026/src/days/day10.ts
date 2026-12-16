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

const isInBounds = (grid: Grid<string>, rowIdx: number, colIdx: number): boolean => grid.isInGrid(rowIdx, colIdx) && grid.get(rowIdx, colIdx) !== "#"

const isInShelter = (grid: Grid<string>, rowIdx: number, colIdx: number): boolean => grid.get(rowIdx, colIdx) === "S"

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

const findStartPoints = (grid: Grid<String>): [number, number][] => {
    const starts: [number, number][] = [];
    for (let i = 0; i < grid.height; i++) {
        for (let j = 0; j < grid.width; j++) {
            if (grid.get(i, j) === "@") {
                starts.push([i, j]);
            }
        }
    }
    
    return starts
}

const getStateString = (positions: [number, number][]): string =>
    positions.map(pos => `${pos[0]}:${pos[1]}`).join(",")

const applyMovement = (grid: Grid<string>, rowIdx: number, colIdx: number, deltaRow: number, deltaCol: number): [number, number] => {
    const newRow = rowIdx + deltaRow
    const newCol = colIdx + deltaCol
    if (!grid.isInGrid(newRow, newCol)) {
        return [rowIdx, colIdx];
    }
    if (grid.get(newRow, newCol) === "#") {
        return [rowIdx, colIdx]
    }
    
    return [newRow, newCol]
}

const minDistanceBroadcast = (grid: Grid<string>): number => {
    const queue = new Queue<[[number, number][], number]>()
    const seen = new Set<string>()
    const starts = findStartPoints(grid)
    queue.enqueue([starts, 0]) 
    let shortestDistance: number | null = null;
    while (shortestDistance === null && queue.size > 0) {
        const [positions, currDist] = queue.dequeue()!
        // getStateString taking over a third of compute time...
        const currState = getStateString(positions)
        if (seen.has(currState)) {
            continue;
        }
        seen.add(currState);
        // check if a robot is out of bounds
        // and discard if so, without enqueueing subsequent points
        if (!positions.every(pos => isInBounds(grid, pos[0], pos[1]))) {
            continue;
        }
        if (positions.every(pos => isInShelter(grid, pos[0], pos[1]))) {
            shortestDistance = currDist;
            break;
        }
        const deltas = [
            [-1, 0],
            [0, 1],
            [1, 0],
            [0, -1]
        ]
        for (const [deltaRow, deltaColumn] of deltas) {
            // applyMovement may not move anything. In which case, we shouldn't enqueue the result and waste compute time
            const newPositions: [number, number][] = []
            let didApply = false
            for (const [r, c] of positions) {
                const [nr, nc] = applyMovement(grid, r, c, deltaRow, deltaColumn)
                if (r !== nr || c !== nc) {
                    didApply = true
                }
                newPositions.push([nr, nc])
            }
            if (didApply) {
                queue.enqueue([newPositions, currDist + 1])
            }
        }
    }
    
    return shortestDistance!
}

const solveRegion = (grid: Grid<string>): number => {
    const starts: [number, number][] = findStartPoints(grid)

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
    const distancesBroadcast = []
    for (const grid of grids) {
        distances.push(solveRegion(grid));
        distancesBroadcast.push(minDistanceBroadcast(grid))
        console.log("finished iter")
    }

    const minDistanceProduct = distances.reduce((a, b) => a * b, 1);
    const part2 = distancesBroadcast.reduce((a, b) => a * b, 1)
    
    return {
        part1: minDistanceProduct,
        part2,
    };
};
