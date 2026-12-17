import type { PQEntry, PriorityQueue } from "./PriorityQueue";

const parent = (i: number) => Math.floor((i - 1) / 2);
const left = (i: number) => 2 * i + 1;
const right = (i: number) => 2 * i + 2;

export class BinaryHeap<T> implements PriorityQueue<T> {
    private count: number = 0;
    private data: PQEntry<T>[] = [];

    private swap(i: number, j: number) {
        const temp = this.data[i];
        this.data[i] = this.data[j];
        this.data[j] = temp;
    }

    add(item: PQEntry<T>): void {
        this.data.push(item);
        let i = this.data.length - 1;
        while (i > 0 && item.priority < this.data[parent(i)].priority) {
            this.swap(i, parent(i));
            i = parent(i);
        }

        this.count++;
    }

    poll(): PQEntry<T> | undefined {
        if (this.data.length == 0) {
            return undefined;
        }
        if (this.data.length === 1) {
            this.count = 0;
            return this.data.pop()!;
        }
        const ret = this.data[0];

        const n = this.data.pop()!;
        this.data[0] = n;
        let i = 0;

        const p = n.priority;
        while (left(i) < this.data.length) {
            const leftChild = this.data[left(i)];
            const rightChild = right(i) < this.data.length ? this.data[right(i)] : null;
            if (leftChild.priority > p && (rightChild === null || rightChild.priority > p)) {
                break;
            }
            let smallestChildIdx = left(i);
            if (rightChild !== null && rightChild.priority < leftChild.priority) {
                smallestChildIdx = right(i);
            }

            this.swap(i, smallestChildIdx);
            i = smallestChildIdx;
        }

        this.count -= 1;
        return ret;
    }

    peek(): PQEntry<T> | undefined {
        if (this.data.length === 0) {
            return undefined;
        }
        return this.data[0];
    }

    size(): number {
        return this.count;
    }
}
