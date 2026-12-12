import { words } from "lodash";

import { readInputLines } from "../utils/input";
import { mangleToFloat } from "../utils/numerics";

type Constraint = Position | OffsetPosition | BetweenPosition;

type Position = {
    type: "position";
    obj: string;
    x: number;
    y: number;
};

type OffsetPosition = {
    type: "offset";
    obj: string;
    from: string;
    x: number;
    y: number;
};

type BetweenPosition = {
    type: "between";
    obj: string;
    a: string;
    b: string;
};

const parseInputLine = (line: string): Constraint => {
    const w = words(line, /[\w|\-]+/gm);
    const obj = w[0];
    if (w[2] === "at") {
        const posX = Number(w[3]);
        const posY = Number(w[4]);
        return { type: "position", obj, x: posX, y: posY };
    }
    if (w[2] == "between") {
        const a = w[3];
        const b = w[5];
        return { type: "between", obj, a, b };
    }
    const x = Number(w[2]);
    const y = Number(w[3]);
    const from = w[5];
    return { type: "offset", obj, x, y, from };
};

type Row = { coeffs: Map<string, number>; x: number; y: number };

const EPS = 1e-9;

const addCoeff = (row: Row, name: string, k: number) => {
    const v = (row.coeffs.get(name) ?? 0) + k;
    if (Math.abs(v) < EPS) row.coeffs.delete(name);
    else row.coeffs.set(name, v);
};

const toRow = (c: Constraint): Row => {
    const row: Row = { coeffs: new Map(), x: 0, y: 0 };
    if (c.type === "between") {
        addCoeff(row, c.obj, 2);
        addCoeff(row, c.a, -1);
        addCoeff(row, c.b, -1);
    } else {
        addCoeff(row, c.obj, 1);
        if (c.type === "offset") {
            addCoeff(row, c.from, -1);
        }
        row.x = c.x;
        row.y = c.y;
    }
    return row;
};

// target -= factor * source
const subtract = (target: Row, source: Row, factor: number) => {
    for (const [name, k] of source.coeffs) addCoeff(target, name, -factor * k);
    target.x -= factor * source.x;
    target.y -= factor * source.y;
};

const solveLinear = (constraints: Constraint[]): Map<string, [number, number]> => {
    // pivot variable -> row where it has coefficient 1 and no other pivots appear
    const pivots = new Map<string, Row>();

    for (const c of constraints) {
        const row = toRow(c);
        for (const [name, k] of [...row.coeffs]) {
            const p = pivots.get(name);
            if (p !== undefined) {
                subtract(row, p, k);
            }
        }
        if (row.coeffs.size === 0) {
            continue;
        }

        const [pivot, k] = [...row.coeffs].reduce((best, e) =>
            Math.abs(e[1]) > Math.abs(best[1]) ? e : best,
        );
        for (const [name, v] of row.coeffs) row.coeffs.set(name, v / k);
        row.x /= k;
        row.y /= k;

        for (const other of pivots.values()) {
            const f = other.coeffs.get(pivot);
            if (f !== undefined) subtract(other, row, f);
        }
        pivots.set(pivot, row);
    }

    // a variable is determined if its row depends on nothing else
    const round = (n: number) => Math.round(n * 1e6) / 1e6;
    const positions = new Map<string, [number, number]>();
    for (const [name, row] of pivots) {
        if (row.coeffs.size === 1) positions.set(name, [round(row.x), round(row.y)]);
    }
    return positions;
};

export const day07: Solver = async (input?: string) => {
    const entries = (input?.split("\n") ?? (await readInputLines("input/day07.txt"))).map(
        parseInputLine,
    );
    const positions = solveLinear(entries);

    return {
        part1: mangleToFloat(
            positions.get("SHOVEL")?.[0] ?? 0,
            positions.get("SHOVEL")?.[1] ?? 123,
        ),
        part2: mangleToFloat(positions.get("X")?.[0] ?? 0, positions.get("X")?.[1] ?? 123),
    };
};

day07();
