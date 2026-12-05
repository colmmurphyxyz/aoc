import { readFileSync } from "fs";

import { getPermutations } from "../utils/combinatorics";
import { baseNDigitsReversed } from "../utils/numerics";

type AppendDigitAction = {
    type: "appenddigit";
    digit: number;
};

type MultiplyAction = {
    type: "multiply";
    operand: number;
};

type DivideAction = {
    type: "divide";
    operand: number;
};

type ReplaceDigitsAction = {
    type: "replacedigits";
    from: string;
    to: string;
};

type OctalAction = {
    type: "octal";
};

type BackspaceAction = {
    type: "backspace";
};

type Action =
    | AppendDigitAction
    | MultiplyAction
    | DivideAction
    | ReplaceDigitsAction
    | OctalAction
    | BackspaceAction;

const parseAction = (s: string): Action => {
    const firstChar = s.charAt(0);
    if (firstChar === "*") {
        return {
            type: "multiply",
            operand: Number(s.slice(1)),
        };
    }
    if (firstChar === "/") {
        return {
            type: "divide",
            operand: Number(s.slice(1)),
        };
    }
    if (firstChar === "o") {
        return {
            type: "octal",
        };
    }
    if (firstChar === "b") {
        return {
            type: "backspace",
        };
    }
    if (s.includes("->")) {
        const [lhs, rhs] = s.split("->");
        return {
            type: "replacedigits",
            from: lhs,
            to: rhs,
        };
    }
    return {
        type: "appenddigit",
        digit: Number(s),
    };
};

const parseInput = (inp: string): Action[] => {
    const res = inp.matchAll(/\[([^\]]*)\]/gm);
    return res
        .map(([_, value]) => value)
        .map(parseAction)
        .toArray();
};

export const toOctal = (num: number): number => {
    let n = num;
    let octalDigits = [];
    while (n > 0) {
        const block = n & 0b111;
        octalDigits.push(block);
        n >>= 3;
    }
    return octalDigits.reduceRight((prev, n) => prev * 10 + n, 0);
};

const invokeAction = (curr: number, action: Action): number => {
    switch (action.type) {
        case "appenddigit": {
            if (curr === 0) {
                return action.digit;
            }
            return curr * 10 + action.digit;
        }
        case "multiply": {
            return curr * action.operand;
        }
        case "divide": {
            return Math.floor(curr / action.operand);
        }
        case "replacedigits": {
            return Number(curr.toString().replaceAll(action.from, action.to));
        }
        case "octal": {
            return Number(baseNDigitsReversed(curr, 8).reverse().join(""));
        }
        case "backspace": {
            return Math.floor(curr / 10);
        }
    }
    throw new Error("Invalid state");
};

const invokeActionSafely = (curr: number, action: Action): number => {
    const prev = curr;
    const nextValue = invokeAction(curr, action);
    if (nextValue >= 10_000) {
        return prev;
    }
    return nextValue;
};

export const day05: Solver = async (input?: string) => {
    const actions = parseInput(input ?? readFileSync("input/day05.txt", "utf-8"));
    const uniqueNumbersPart1 = new Set<number>();
    for (let i = 0; i <= 3; i++) {
        const permutations = getPermutations(actions, i);
        for (const perm of permutations) {
            uniqueNumbersPart1.add(perm.reduce((prev, action) => invokeAction(prev, action), 0));
        }
    }

    const seen = new Set<number>();
    const stack: number[] = [0];
    while (stack.length > 0) {
        const n = stack.pop()!;
        for (const action of actions) {
            const k = invokeActionSafely(n, action);
            if (seen.has(k)) {
                continue;
            }
            seen.add(k);
            stack.push(k);
        }
    }

    return {
        part1: uniqueNumbersPart1.keys().reduce((a, b) => a + b, 0),
        part2: seen.keys().reduce((a, b) => a + b, 0),
    };
};
