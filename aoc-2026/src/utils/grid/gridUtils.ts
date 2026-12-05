import { ArrayGrid } from "./ArrayGrid";
import { type Grid } from "./grid";

export const createBoolGrid = (data: string[], positiveChar: string): Grid<boolean> => {
    return new ArrayGrid(data.map((line) => line.split("").map((char) => char === positiveChar)));
};
