import { day01 } from "./days/day01";
import { measureTimeMillis } from "./utils/time";

const days = [day01];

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

const runSingleDay = (dayNumber: number) => {
    const day = days[dayNumber - 1];
    const [res1, runtime1] = measureTimeMillis(day.part1);
    const [res2, runtime2] = measureTimeMillis(day.part2);
    console.log(
        `Day ${dayNumber.toString().padStart(2, "0")} Part 1: ${runtime1.toPrecision(4)} ms\t\t${res1}`,
    );
    console.log(
        `Day ${dayNumber.toString().padStart(2, "0")} Part 2: ${runtime2.toPrecision(4)} ms\t\t${res2}`,
    );
};

const runAllDays = () => {
    for (let i = 1; i <= days.length; i++) {
        runSingleDay(i);
        console.log("");
    }
};

const main = () => {
    const dayNumber = getDay();
    if (dayNumber === undefined) {
        runAllDays();
    } else {
        runSingleDay(dayNumber);
    }
};

main();
