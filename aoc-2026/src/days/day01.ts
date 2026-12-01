import { getLines } from "../utils/input";

const part1 = async (): Promise<number> => {
    const lines = getLines("input/day01.txt");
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
    }

    return a![0] * b![0] * c![0];
};

const part2 = async (): Promise<number> => {
    const lines = getLines("input/day01.txt");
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
    for (const [n, count] of counts.entries()) {
        if (a && count < a[1]) {
            c = b;
            b = a;
            a = [n, count];
        } else if (b && count < b[1]) {
            c = b;
            b = [n, count];
        } else if (c && count < c[1]) {
            c = [n, count];
        } else if (a === null) {
            a = [n, count];
        } else if (b === null) {
            b = [n, count];
        } else if (c === null) {
            c = [n, count];
        }
    }

    return a![0] * b![0] * c![0];
};

export const day01 = {
    part1,
    part2,
};
