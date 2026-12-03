import { Grid } from "./grid";

export const createBoolGrid = (data: string[], positiveChar: string): Grid<boolean> => {
    return new Grid(data.map((line) => line.split("").map((char) => char === positiveChar)));
};
