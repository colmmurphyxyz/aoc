import { SimpleAdjacencyMatrix } from "../utils/graph";
import { readInputLines } from "../utils/input";
import { nums } from "../utils/strings";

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
    const centreDistancesSets = cornerDistances.map((corner) =>
        new Set(corner.map(({ vertex, distance }) => `${vertex}-${distance}`)),
    );
    const common = centreDistancesSets.reduce((a, b) => a.intersection(b))
    
    // const a = [11, 20]
    // const b = [10, 22]
    // const c = [12, 20]
    const a = [47,30]
    const b = [29,59]
    const c = [56,35]

    const targetVertex = 2026
    const da = graph.bfs(1).find(({vertex}) => vertex === targetVertex)?.distance
    const db = graph.bfs(2).find(({vertex}) => vertex === targetVertex)?.distance
    const dc = graph.bfs(3).find(({vertex}) => vertex === targetVertex)?.distance

    // brute force solution
    // Could use maths to work out the intersection point of all "circles"
    // but it seems my input has multiple solutions (all 3 circles intersect at multiple points) leaving a "line" of possible answers
    // See: https://www.desmos.com/calculator/vlabvjvsi6
    let part2 = -1
    for (let x = 0; x < 1000; x++) {
        for (let y = 0; y < 1000; y++) {
            if (Math.abs(x - a[0]) + Math.abs(y - a[1]) !== da) {
                continue
            }
            if (Math.abs(x - b[0]) + Math.abs(y - b[1]) !== db) {
                continue
            }
            if (Math.abs(x - c[0]) + Math.abs(y - c[1]) !== dc) {
                continue
            }
            // mangle coordinates into a float to keep things in number-land
            let y2 = y
            while (y2 > 1) {
                y2 /= 10
            }
            part2 = x + y2
            x += 1000
            break;
        }
    }

    return {
        part1: Number(common.keys().toArray()[0].split("-")[0]),
        part2,
    };
};