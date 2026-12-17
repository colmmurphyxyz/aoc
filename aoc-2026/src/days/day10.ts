import { readFileSync } from "fs";

import { max } from "lodash";
import Queue from "yocto-queue";

import { ArrayGrid, type Grid } from "../utils/grid";
import { BinaryHeap, type PriorityQueue } from "../utils/priority-queue";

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

const isInBounds = (grid: Grid<string>, rowIdx: number, colIdx: number): boolean =>
    grid.isInGrid(rowIdx, colIdx) && grid.get(rowIdx, colIdx) !== "#";

const isInShelter = (grid: Grid<string>, rowIdx: number, colIdx: number): boolean =>
    grid.get(rowIdx, colIdx) === "S";

const gridBfs = (
    grid: Grid<string>,
    startRow: number,
    startCol: number,
): Map<number, Map<number, number>> => {
    const ret = new Map<number, Map<number, number>>();
    const queue = new Queue<{ pos: [number, number]; cost: number }>();
    queue.enqueue({ pos: [startRow, startCol], cost: 0 });
    while (queue.size > 0) {
        const { pos, cost } = queue.dequeue()!;
        if (ret.getOrInsert(pos[0], new Map()).has(pos[1])) {
            continue;
        }
        ret.get(pos[0])!.set(pos[1], cost);
        for (const a of getAdjacentCoords(grid, pos[0], pos[1])) {
            if (!ret.get(a[0])?.has(a[1])) {
                queue.enqueue({ pos: a, cost: cost + 1 });
            }
        }
    }

    return ret;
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

const findPoints = (grid: Grid<String>, target: string): [number, number][] => {
    const starts: [number, number][] = [];
    for (let i = 0; i < grid.height; i++) {
        for (let j = 0; j < grid.width; j++) {
            if (grid.get(i, j) === target) {
                starts.push([i, j]);
            }
        }
    }

    return starts;
};

const getStateString = (positions: [number, number][]): string =>
    positions.map((pos) => `${pos[0]}:${pos[1]}`).join(",");

const applyMovement = (
    grid: Grid<string>,
    rowIdx: number,
    colIdx: number,
    deltaRow: number,
    deltaCol: number,
): [number, number] => {
    const newRow = rowIdx + deltaRow;
    const newCol = colIdx + deltaCol;
    if (!grid.isInGrid(newRow, newCol)) {
        return [rowIdx, colIdx];
    }
    if (grid.get(newRow, newCol) === "#") {
        return [rowIdx, colIdx];
    }

    return [newRow, newCol];
};

const getMinDistanceToShelter = (
    rowIdx: number,
    colIdx: number,
    distances: Array<Map<number, Map<number, number>>>,
): number => {
    let best = Infinity;
    for (const map of distances) {
        const d = map.get(rowIdx)?.get(colIdx);
        if (d !== undefined) {
            best = Math.min(best, d);
        }
    }

    return best;
};

const minDistanceBroadcast = (grid: Grid<string>): number => {
    const pq: PriorityQueue<{ positions: [number, number][]; path: string; currDist: number }> =
        new BinaryHeap();
    const seen = new Set<string>();
    const starts = findPoints(grid, "@");
    const shelters = findPoints(grid, "S");

    const shelterDistances = shelters.map((s) => gridBfs(grid, s[0], s[1]));

    pq.add({ positions: starts, currDist: 0, path: "", priority: 0 });
    let shortestDistance: number | null = null;
    while (pq.size() > 0 && shortestDistance === null) {
        const { positions, currDist, path } = pq.poll()!;
        const currState = getStateString(positions);
        if (seen.has(currState)) {
            continue;
        }
        seen.add(currState);
        // check if a robot is out of bounds
        // and discard if so, without enqueueing subsequent points
        if (!positions.every((pos) => isInBounds(grid, pos[0], pos[1]))) {
            continue;
        }
        if (positions.every((pos) => isInShelter(grid, pos[0], pos[1]))) {
            console.log(path);
            console.log(path.length);
            shortestDistance = currDist;
            break;
        }
        const deltas = [
            [-1, 0, "U"],
            [0, 1, "R"],
            [1, 0, "D"],
            [0, -1, "L"],
        ] as const;
        for (const [deltaRow, deltaColumn, dir] of deltas) {
            // applyMovement may not move anything. In which case, we shouldn't enqueue the result and waste compute time
            const newPositions: [number, number][] = [];
            let didApply = false;
            for (const [r, c] of positions) {
                const [nr, nc] = applyMovement(grid, r, c, deltaRow, deltaColumn);
                if (r !== nr || c !== nc) {
                    didApply = true;
                }
                newPositions.push([nr, nc]);
            }
            if (didApply && !seen.has(getStateString(newPositions))) {
                const h = max(
                    newPositions.map((p) => getMinDistanceToShelter(p[0], p[1], shelterDistances)),
                )!;
                pq.add({
                    positions: newPositions,
                    currDist: currDist + 1,
                    path: path + dir,
                    priority: currDist + 1 + h,
                });
            }
        }
    }

    return shortestDistance!;
};

const solveRegion = (grid: Grid<string>): number => {
    const starts: [number, number][] = findPoints(grid, "@");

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
    const distancesBroadcast = [];
    for (const grid of grids) {
        distances.push(solveRegion(grid));
        distancesBroadcast.push(minDistanceBroadcast(grid));
    }

    const minDistanceProduct = distances.reduce((a, b) => a * b, 1);
    const part2 = distancesBroadcast.reduce((a, b) => a * b, 1);

    return {
        part1: minDistanceProduct,
        part2,
    };
};
