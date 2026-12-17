import { AbstractGrid } from "./AbstractGrid";
import type { Grid } from "./grid";

export class ArrayGrid<T> extends AbstractGrid<T> {
    private data: T[][];

    get height() {
        return this.data.length;
    }
    get width() {
        return this.data[0].length;
    }

    constructor(data: T[][]) {
        super();
        this.data = data;
    }

    static fromStringList(strings: string[]): ArrayGrid<string> {
        return new ArrayGrid(strings.map((it) => it.split("")));
    }

    get(rowIdx: number, colIdx: number): T {
        return this.data[rowIdx][colIdx];
    }

    getOrElse<D>(rowIdx: number, colIdx: number, def: D): T | D {
        if (rowIdx < 0 || rowIdx >= this.height || colIdx < 0 || colIdx >= this.width) {
            return def;
        }
        return this.get(rowIdx, colIdx);
    }

    set(rowIdx: number, colIdx: number, value: T) {
        this.data[rowIdx][colIdx] = value;
    }

    isInGrid(rowIdx: number, colIdx: number): boolean {
        return rowIdx >= 0 && rowIdx < this.height && colIdx >= 0 && colIdx < this.width;
    }

    override toString() {
        return this.data.map((it) => it.join("")).join("\n");
    }

    override equals(other: Grid<T>) {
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
