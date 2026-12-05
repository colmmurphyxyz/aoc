export interface Grid<T> {
    height: number;
    width: number;
    get(rowIdx: number, colIdx: number): T;
    getOrElse<D>(rowIdx: number, colIdx: number, defaultValue: D): T | D;
    set(rowIdx: number, colIdx: number, value: T): void;
    isInGrid(rowIdx: number, colIdx: number): boolean;
    getNorth(rowIdx: number, colIdx: number): T | undefined;
    getNorthEast(rowIdx: number, colIdx: number): T | undefined;
    getEast(rowIdx: number, colIdx: number): T | undefined;
    getSouthEast(rowIdx: number, colIdx: number): T | undefined;
    getSouth(rowIdx: number, colIdx: number): T | undefined;
    getSouthWest(rowIdx: number, colIdx: number): T | undefined;
    getWest(rowIdx: number, colIdx: number): T | undefined;
    getNorthWest(rowIdx: number, colIdx: number): T | undefined;
    getAdjacent(rowIdx: number, colIdx: number): Array<T | undefined>;
    getDirectlyAdjacent(rowIdx: number, colIdx: number): Array<T | undefined>;
}
