export const nums = (input: string): number[] =>
    input
        .matchAll(/(-|\+)?\d+(\.\d+)?/gm)
        .map((x) => x[0])
        .map(Number)
        .toArray();
