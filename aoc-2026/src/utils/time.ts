export const measureTimeMillis = async <T>(fn: () => T): Promise<[Awaited<T>, number]> => {
    const start = performance.now();
    const result = await fn();
    return [result, performance.now() - start];
};
