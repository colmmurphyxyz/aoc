import type { Grid } from "./grid";

export abstract class AbstractGrid<T> implements Grid<T> {
    abstract height: number;
    abstract width: number;
    abstract get(rowIdx: number, colIdx: number): T;
    abstract getOrElse<D>(rowIdx: number, colIdx: number, defaultValue: D): T | D;
    abstract set(rowIdx: number, colIdx: number, value: T): void;
    abstract isInGrid(rowIdx: number, colIdx: number): boolean;

    getNorth(rowIdx: number, colIdx: number) {
        if (rowIdx === 0) {
            return undefined;
        }
        return this.get(rowIdx - 1, colIdx);
    }

    getNorthEast(rowIdx: number, colIdx: number) {
        if (rowIdx === 0 || colIdx >= this.width) {
            return undefined;
        }
        return this.get(rowIdx - 1, colIdx + 1);
    }

    getEast(rowIdx: number, colIdx: number) {
        if (colIdx >= this.width) {
            return undefined;
        }
        return this.get(rowIdx, colIdx + 1);
    }

    getSouthEast(rowIdx: number, colIdx: number) {
        if (rowIdx >= this.height || colIdx >= this.width) {
            return undefined;
        }
        return this.get(rowIdx + 1, colIdx + 1);
    }

    getSouth(rowIdx: number, colIdx: number) {
        if (rowIdx + 1 >= this.height) {
            return undefined;
        }
        return this.get(rowIdx + 1, colIdx);
    }

    getSouthWest(rowIdx: number, colIdx: number) {
        if (rowIdx >= this.height || colIdx <= 0) {
            return undefined;
        }
        return this.get(rowIdx + 1, colIdx - 1);
    }

    getWest(rowIdx: number, colIdx: number) {
        if (colIdx <= 0) {
            return undefined;
        }
        return this.get(rowIdx, colIdx - 1);
    }

    getNorthWest(rowIdx: number, colIdx: number) {
        if (rowIdx <= 0 || colIdx <= 0) {
            return undefined;
        }
        return this.get(rowIdx - 1, colIdx + 1);
    }

    getAdjacent(rowIdx: number, colIdx: number): Array<T | undefined> {
        return [
            this.getNorth(rowIdx, colIdx),
            this.getNorthEast(rowIdx, colIdx),
            this.getEast(rowIdx, colIdx),
            this.getSouthEast(rowIdx, colIdx),
            this.getSouth(rowIdx, colIdx),
            this.getSouthWest(rowIdx, colIdx),
            this.getWest(rowIdx, colIdx),
            this.getNorthWest(rowIdx, colIdx),
        ];
    }

    getDirectlyAdjacent(rowIdx: number, colIdx: number): Array<T | undefined> {
        return [
            this.getNorth(rowIdx, colIdx),
            this.getEast(rowIdx, colIdx),
            this.getSouth(rowIdx, colIdx),
            this.getWest(rowIdx, colIdx),
        ];
    }

    equals(other: Grid<T>) {
        if (this.height !== other.height || this.width !== other.width) {
            return false;
        }
        for (let rowIdx = 0; rowIdx < this.height; rowIdx++) {
            for (let colIdx = 0; colIdx < this.width; colIdx++) {
                if (this.get(rowIdx, colIdx) !== other.get(rowIdx, colIdx)) {
                    return false;
                }
            }
        }

        return true;
    }
}
