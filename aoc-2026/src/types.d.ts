type Solution = {
    part1: number;
    part2: number;
};

type Solver = (input?: string) => Solution | Promise<Solution>;
