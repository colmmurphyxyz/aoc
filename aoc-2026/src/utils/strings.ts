export const nums = (input: string): number[] =>
    /(-|\+)?\d+(\.\d+)?/.exec(input)?.map(Number) ?? [];
