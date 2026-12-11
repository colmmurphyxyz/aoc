import { SimpleAdjacencyMatrix } from "../utils/graph";
import { readInputLines } from "../utils/input";
import { nums } from "../utils/strings";

const tryFindPosition = (
    lightNum: number,
    positions: Map<number, [number, number]>,
    bfsCache: Map<number, Map<number, number>>,
): [number, number] | undefined => {
    const distances: [[number, number], number][] = [];
    for (const known of positions.keys()) {
        const dist = bfsCache.get(known)!.get(lightNum);
        if (dist !== undefined) {
            const knownPos = positions.get(known)!;
            distances.push([knownPos, dist]);
        }
    }

    const transformed = distances.map(([pos, dist]) => ({
        u: pos[0] + pos[1],
        v: pos[0] - pos[1],
        d: dist,
    }));
    const uValues = new Set<number>();
    const vValues = new Set<number>();
    for (const p of transformed) {
        uValues.add(p.u - p.d);
        uValues.add(p.u + p.d);
        vValues.add(p.v - p.d);
        vValues.add(p.v + p.d);
    }

    let position: [number, number] | undefined = undefined;
    for (const u of uValues) {
        for (const v of vValues) {
            if ((u + v) % 2 !== 0) {
                continue;
            }

            const x = (u + v) / 2;
            const y = (u - v) / 2;

            const valid = distances.every(
                ([pos, d]) => Math.abs(x - pos[0]) + Math.abs(y - pos[1]) === d,
            );

            if (!valid) {
                continue;
            }
            // more than one possible solution: discard
            if (position !== undefined) {
                return undefined;
            }
            position = [x, y];
        }
    }

    return position;
};

export const day06: Solver = async (input?: string) => {
    const inputLines = input?.split("\n") ?? (await readInputLines("input/day06.txt"));
    const graph = new SimpleAdjacencyMatrix(2027);
    for (const line of inputLines) {
        const [source, rest] = line.split("-");
        const src = Number(source);
        const dests = nums(rest);

        for (const dest of dests) {
            graph.addEdge({ source: { data: src }, destination: { data: dest }, weight: 1 });
        }
    }

    // Part 1: "middle element" is the item equidistant from the four corners of the graph.
    // i.e. the 4 vertices with degree=2 whose adjacent vertices have degree=3
    const corners = Array.from({ length: graph.size }, (_, index) => index).filter(
        (data) => graph.degree({ data }) === 2,
    );

    const cornerDistances = corners.map((corner) => graph.bfs(corner));
    const centreDistancesSets = cornerDistances.map(
        (corner) => new Set(corner.map(({ vertex, distance }) => `${vertex}-${distance}`)),
    );
    const common = centreDistancesSets.reduce((a, b) => a.intersection(b));

    const totalVertices = 2026;
    const targetVertex = 2026;
    const positions = new Map<number, [number, number]>([
        [1, [47, 30]],
        [2, [29, 59]],
        [3, [56, 35]],
    ]);
    const bfsCache = new Map<number, Map<number, number>>();
    for (let i = 1; i <= 3; i++) {
        const bfs = graph.bfs(i);
        if (!bfsCache.has(i)) {
            bfsCache.set(i, new Map());
        }
        for (const { vertex: target, distance } of bfs) {
            bfsCache.get(i)!.set(target, distance);
        }
    }
    let targetPos: [number, number] | undefined = undefined;
    while (targetPos === undefined) {
        for (let i = 1; i <= totalVertices; i++) {
            if (positions.has(i)) {
                continue;
            }
            // if i's position derivable from other known lights, store it and run a BFS from it
            const newPos = tryFindPosition(i, positions, bfsCache);
            if (newPos !== undefined) {
                if (i === targetVertex) {
                    targetPos = newPos;
                    break;
                }
                positions.set(i, newPos);
                const bfs = graph.bfs(i);
                if (!bfsCache.has(i)) {
                    bfsCache.set(i, new Map());
                }
                for (const { vertex: target, distance } of bfs) {
                    bfsCache.get(i)!.set(target, distance);
                }
            }
        }
    }

    // mangle coordinates into a float to keep things in number-land
    let part2;
    let y2 = targetPos![1];
    while (y2 > 1) {
        y2 /= 10;
    }
    part2 = targetPos![0] + y2;
    return {
        part1: Number(common.keys().toArray()[0].split("-")[0]),
        part2,
    };
};

day06();
