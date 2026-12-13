import { ArrayGrid } from "./ArrayGrid";
import { type Grid } from "./grid";

export const createBoolGrid = (data: string[], positiveChar: string): Grid<boolean> => {
    return new ArrayGrid(data.map((line) => line.split("").map((char) => char === positiveChar)));
};

export const renderStringGrid = (grid: Grid<string>): string => {
    let ret = "";
    for (let rowIdx = 0; rowIdx < grid.height; rowIdx++) {
        for (let colIdx = 0; colIdx < grid.width; colIdx++) {
            ret += grid.get(rowIdx, colIdx);
        }
        ret += "\n";
    }
    return ret;
};
