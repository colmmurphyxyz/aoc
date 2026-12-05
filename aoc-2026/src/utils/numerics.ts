export const baseNDigitsReversed = (num: number, base: number): number[] => {
    if (num === 0) {
        return [0];
    }
    const digits = [];
    let n = num;
    while (n > 0) {
        const div = Math.floor(n / base);
        const mod = n % base;
        digits.push(mod);
        n = div;
    }

    return digits;
};
