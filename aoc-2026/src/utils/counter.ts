export const countOccurrences = <T>(items: Iterable<T>): Map<T, number> => {
    const res = new Map<T, number>();
    for (const item of items) {
        if (res.has(item)) {
            res.set(item, res.get(item)! + 1);
        } else {
            res.set(item, 1);
        }
    }

    return res;
};
