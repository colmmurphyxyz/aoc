import { day01 } from "./days/day01";
import { day02 } from "./days/day02";
import { day03 } from "./days/day03";
import { day04 } from "./days/day04";
import { day05 } from "./days/day05";
import { day06 } from "./days/day06";
import { day07 } from "./days/day07";
import { day08 } from "./days/day08";
import { day09 } from "./days/day09";
import { day10 } from "./days/day10";
import { day11 } from "./days/day11";
import { measureTimeMillis } from "./utils/time";

const days: Solver[] = [day01, day02, day03, day04, day05, day06, day07, day08, day09, day10, day11];

const getDay = () => {
    const args = process.argv;
    for (let i = 0; i < args.length - 1; i++) {
        const arg = args[i];
        if (arg === "--day") {
            const num = args[i + 1];
            return Number(num);
        }
    }
    return undefined;
};

const formatRuntime = (runtime: number): string => {
    return `${runtime.toPrecision(8)} ms`.padEnd(15, " ");
};

const runSingleDay = async (dayNumber: number) => {
    const day = days[dayNumber - 1];
    const [{ part1, part2 }, runtime] = await measureTimeMillis(day);
    const res1 = part1.toString().padStart(15, " ");
    const res2 = part2.toString().padStart(15, " ");
    console.log(
        `Day ${dayNumber.toString().padStart(2, "0")}: ${formatRuntime(runtime)} ${res1} ${res2}`,
    );
};

const runAllDays = async () => {
    for (let i = 1; i <= days.length; i++) {
        await runSingleDay(i);
        console.log("");
    }
};

const main = async () => {
    const dayNumber = getDay();
    if (dayNumber === undefined) {
        await runAllDays();
    } else {
        await runSingleDay(dayNumber);
    }
};

void main();
