export class Grid<T> {
    private data: T[][];

    get height() {
        return this.data.length;
    }
    get width() {
        return this.data[0].length;
    }

    constructor(data: T[][]) {
        this.data = data;
    }

    static fromStringList(strings: string[]): Grid<string> {
        return new Grid(strings.map((it) => it.split("")));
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
        return rowIdx >= 0 && rowIdx < this.width && colIdx > 0 && colIdx < this.height;
    }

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
        if (rowIdx >= this.height) {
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

    toString() {
        return this.data.map((it) => it.join("")).join("\n");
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
