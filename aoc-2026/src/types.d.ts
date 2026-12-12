type Solution = {
    part1: number | string;
    part2: number | string;
};

type Solver = (input?: string) => Solution | Promise<Solution>;
