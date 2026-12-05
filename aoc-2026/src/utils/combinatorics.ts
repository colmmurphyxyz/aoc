export function* getPermutations<T>(source: T[], pick: number): Generator<T[]> {
    if (pick === 0) {
        yield [];
        return;
    }

    for (const element of source) {
        for (const rest of getPermutations(source, pick - 1)) {
            yield [element, ...rest];
        }
    }
}
