import { getLines } from "../utils/input";

export const day01 = async (input?: string): Promise<Solution> => {
    const lines = input?.split("\n") ?? getLines("input/day01.txt");
    const counts = new Map<number, number>();
    for await (const line of lines) {
        const num = Number(line);
        if (!counts.has(num)) {
            counts.set(num, 1);
        } else {
            counts.set(num, counts.get(num)! + 1);
        }
    }
    let a: [number, number] | null = null;
    let b: [number, number] | null = null;
    let c: [number, number] | null = null;
    let x: [number, number] | null = null;
    let y: [number, number] | null = null;
    let z: [number, number] | null = null;
    for (const [n, count] of counts.entries()) {
        if (a && count > a[1]) {
            c = b;
            b = a;
            a = [n, count];
        } else if (b && count > b[1]) {
            c = b;
            b = [n, count];
        } else if (c && count > c[1]) {
            c = [n, count];
        } else if (a === null) {
            a = [n, count];
        } else if (b === null) {
            b = [n, count];
        } else if (c === null) {
            c = [n, count];
        }

        if (z && count < z[1]) {
            x = y;
            y = z;
            z = [n, count];
        } else if (y && count < y[1]) {
            x = y;
            y = [n, count];
        } else if (x && count < x[1]) {
            x = [n, count];
        } else if (z === null) {
            z = [n, count];
        } else if (y === null) {
            y = [n, count];
        } else if (x === null) {
            x = [n, count];
        }
    }

    return {
        part1: a![0] * b![0] * c![0],
        part2: x![0] * y![0] * z![0],
    };
};
