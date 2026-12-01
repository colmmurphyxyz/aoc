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

const formatRuntime = (runtime: number): string => {
    return `${runtime.toPrecision(8)} ms`.padEnd(15, " ");
};

const runSingleDay = async (dayNumber: number) => {
    const day = days[dayNumber - 1];
    const [res1, runtime1] = await measureTimeMillis(day.part1);
    const [res2, runtime2] = await measureTimeMillis(day.part2);
    console.log(
        `Day ${dayNumber.toString().padStart(2, "0")} Part 1: ${formatRuntime(runtime1)}${res1}`,
    );
    console.log(
        `Day ${dayNumber.toString().padStart(2, "0")} Part 2: ${formatRuntime(runtime2)}${res2}`,
    );
};

const runAllDays = async () => {
    for (let i = 1; i <= days.length; i++) {
        await runSingleDay(i);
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
