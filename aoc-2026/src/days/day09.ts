import { ArrayGrid, type Grid } from "../utils/grid";
import { readInputLines } from "../utils/input";

enum Connectability {
    Must = 2,
    May = 1,
    Cant = 0,
}

const { Must, May, Cant } = Connectability;

const parseInput = (inputLines: string[]) => ArrayGrid.fromStringList(inputLines);

const printTimeMap = new Map([
    ["|", 2],
    ["-", 3],
    ["F", 5],
    ["7", 7],
    ["L", 11],
    ["J", 13],
]);

const timeToPrint = (trace: string, rowIdx: number, colIdx: number): number => {
    const baseTime = printTimeMap.get(trace);
    if (baseTime === undefined) {
        return 0;
    }
    const positionFactor = 1 + rowIdx + 1000 * colIdx;
    return baseTime * positionFactor;
};

const mustConnectBelow = (trace: string | undefined): boolean =>
    trace === "|" || trace === "F" || trace === "7";
const mustConnectLeft = (trace: string | undefined): boolean =>
    trace === "-" || trace === "7" || trace === "J";
const mustConnectAbove = (trace: string | undefined): boolean =>
    trace === "|" || trace === "L" || trace === "J";
const mustConnectRight = (trace: string | undefined): boolean =>
    trace === "-" || trace === "F" || trace === "L";

const getConnectability = (trace: string | undefined, mustConnect: boolean): Connectability => {
    if (mustConnect) {
        return Must;
    }
    if (trace === ".") {
        return May;
    }
    return Cant;
};

const cmp = <T>(a: T[], b: (T | undefined)[]): boolean =>
    [0, 1, 2, 3].every((i) => a[i] === b[i] || b[i] === undefined);

const pipeMustBeConnectable = [Must, Cant, Must, Cant];
const hyphenMustBeConnectable = [Cant, Must, Cant, Must];
const fMustBeConnectable = [Cant, Must, Must, Cant];
const sevenMustBeConnectable = [Cant, Cant, Must, Must];
const lMustBeConnectable = [Must, Must, Cant, Cant];
const jMustBeConnectable = [Must, Cant, Cant, Must];
const toMayBeConnectable = (arr: Connectability[]) => arr.map((x) => (x === Must ? true : false));
const pipeMayBeConnectable = toMayBeConnectable(pipeMustBeConnectable);
const hyphenMayBeConnectable = toMayBeConnectable(hyphenMustBeConnectable);
const fMayBeConnectable = toMayBeConnectable(fMustBeConnectable);
const sevenMayBeConnectable = toMayBeConnectable(sevenMustBeConnectable);
const lMayBeConnectable = toMayBeConnectable(lMustBeConnectable);
const jMayBeConnectable = toMayBeConnectable(jMustBeConnectable);

const findTrace = (grid: Grid<string>, rowIdx: number, colIdx: number): string | undefined => {
    const neighbours = [
        grid.getNorth(rowIdx, colIdx),
        grid.getEast(rowIdx, colIdx),
        grid.getSouth(rowIdx, colIdx),
        grid.getWest(rowIdx, colIdx),
    ];
    const open = [
        getConnectability(neighbours[0], mustConnectBelow(neighbours[0])),
        getConnectability(neighbours[1], mustConnectLeft(neighbours[1])),
        getConnectability(neighbours[2], mustConnectAbove(neighbours[2])),
        getConnectability(neighbours[3], mustConnectRight(neighbours[3])),
    ];
    // `open` lists the connectability states of the North, East, South, West sides in that order
    // 81 possible values for `open`
    const mustConnectCount = open.filter((o) => o === Connectability.Must).length;
    if (mustConnectCount === 2) {
        const mustOpen = open.map((o) => (o === Must ? Must : Cant));
        if (cmp(mustOpen, pipeMustBeConnectable)) {
            return "|";
        } else if (cmp(mustOpen, hyphenMustBeConnectable)) {
            return "-";
        } else if (cmp(mustOpen, fMustBeConnectable)) {
            return "F";
        } else if (cmp(mustOpen, sevenMustBeConnectable)) {
            return "7";
        } else if (cmp(mustOpen, lMustBeConnectable)) {
            return "L";
        } else if (cmp(mustOpen, jMustBeConnectable)) {
            return "J";
        }
    }
    // no connections to existing traces possible
    // try placing a trace that connects to one other trace, and an empty square
    // with no other blank adjacent squares
    // Or to two empty squares with no other available squares
    const mayConnectCount = open.filter((o) => o === May).length;
    const cantConnectCount = open.filter((o) => o === Cant).length;
    if (
        (mustConnectCount === 1 && mayConnectCount === 1) ||
        (mayConnectCount === 2 && cantConnectCount === 2)
    ) {
        const semiOpen = open.map((o) => (o === Must || o === May ? true : false));
        if (cmp(semiOpen, pipeMayBeConnectable)) {
            return "|";
        } else if (cmp(semiOpen, hyphenMayBeConnectable)) {
            return "-";
        } else if (cmp(semiOpen, fMayBeConnectable)) {
            return "F";
        } else if (cmp(semiOpen, sevenMayBeConnectable)) {
            return "7";
        } else if (cmp(semiOpen, lMayBeConnectable)) {
            return "L";
        } else if (cmp(semiOpen, jMayBeConnectable)) {
            return "J";
        }
    }

    return undefined;
};

export const day09: Solver = async (input?: string | undefined) => {
    const grid = parseInput(input?.split("\n") ?? (await readInputLines("input/day09.txt")));
    const w = grid.width;
    const h = grid.height;

    let didChangeTrace = true;
    while (didChangeTrace) {
        didChangeTrace = false;
        for (let rowIdx = 0; rowIdx < h; rowIdx++) {
            for (let colIdx = 0; colIdx < w; colIdx++) {
                const curr = grid.get(rowIdx, colIdx);
                if (curr !== ".") {
                    continue;
                }
                const trace = findTrace(grid, rowIdx, colIdx);
                if (trace === undefined) {
                    continue;
                }
                grid.set(rowIdx, colIdx, trace);
                didChangeTrace = true;
            }
        }
    }
    let totalCost = 0;
    for (let rowIdx = 0; rowIdx < h; rowIdx++) {
        for (let colIdx = 0; colIdx < w; colIdx++) {
            totalCost += timeToPrint(grid.get(rowIdx, colIdx), rowIdx, colIdx);
        }
    }

    return {
        part1: totalCost,
        part2: -1,
    };
};
