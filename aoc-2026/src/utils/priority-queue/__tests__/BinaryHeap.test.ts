import { describe, test, expect } from "bun:test";

import { BinaryHeap } from "../BinaryHeap";
import type { PQEntry } from "../PriorityQueue";

describe("BinaryHeap", () => {
    const entry = <T>(value: T, priority: number): PQEntry<T> => ({
        ...value,
        priority,
    });

    describe("add()", () => {
        test("adds a single element", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));

            expect(heap.size()).toBe(1);
            expect(heap.peek()).toEqual(entry("A", 10));
        });

        test("maintains min-heap ordering after insertion", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", 5));
            heap.add(entry("C", 20));
            heap.add(entry("D", 1));

            expect(heap.peek()).toEqual(entry("D", 1));
            expect(heap.size()).toBe(4);
        });

        test("handles elements inserted in ascending order", () => {
            const heap = new BinaryHeap<number>();

            for (let i = 1; i <= 5; i++) {
                heap.add(entry(i, i));
            }

            expect(heap.peek()).toEqual(entry(1, 1));
            expect(heap.size()).toBe(5);
        });

        test("handles elements inserted in descending order", () => {
            const heap = new BinaryHeap<number>();

            for (let i = 5; i >= 1; i--) {
                heap.add(entry(i, i));
            }

            expect(heap.peek()).toEqual(entry(1, 1));
            expect(heap.size()).toBe(5);
        });

        test("handles duplicate priorities", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 5));
            heap.add(entry("B", 5));
            heap.add(entry("C", 5));

            expect(heap.size()).toBe(3);
            expect(heap.peek()?.priority).toBe(5);
        });

        test("handles negative priorities", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", -5));
            heap.add(entry("C", -10));

            expect(heap.peek()).toEqual(entry("C", -10));
        });
    });

    describe("poll()", () => {
        test("returns the element with the smallest priority", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", 5));
            heap.add(entry("C", 20));

            expect(heap.poll()).toEqual(entry("B", 5));
        });

        test("removes elements in ascending priority order", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", 5));
            heap.add(entry("C", 20));
            heap.add(entry("D", 1));
            heap.add(entry("E", 15));

            const results = [];

            while (heap.size() > 0) {
                results.push(heap.poll());
            }

            expect(results.map((x) => x!.priority)).toEqual([1, 5, 10, 15, 20]);
        });

        test("updates size after removing an element", () => {
            const heap = new BinaryHeap<number>();

            heap.add(entry(1, 10));
            heap.add(entry(2, 5));
            heap.add(entry(3, 20));

            heap.poll();

            expect(heap.size()).toBe(2);
        });

        test("handles polling a single-element heap", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));

            expect(heap.poll()).toEqual(entry("A", 10));
            expect(heap.size()).toBe(0);
        });

        test("handles polling until the heap is empty", () => {
            const heap = new BinaryHeap<number>();

            heap.add(entry(1, 3));
            heap.add(entry(2, 1));
            heap.add(entry(3, 2));

            heap.poll();
            heap.poll();
            heap.poll();

            expect(heap.size()).toBe(0);
        });

        test("maintains ordering with duplicate priorities", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 3));
            heap.add(entry("B", 1));
            heap.add(entry("C", 3));
            heap.add(entry("D", 2));

            const results = [];

            while (heap.size() > 0) {
                results.push(heap.poll()!.priority);
            }

            expect(results).toEqual([1, 2, 3, 3]);
        });

        test("returns undefined on an empty heap", () => {
            const heap = new BinaryHeap<string>();
            expect(heap.poll()).toBeUndefined();
        });
    });

    describe("peek()", () => {
        test("returns the smallest element without removing it", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", 5));

            expect(heap.peek()).toEqual(entry("B", 5));
            expect(heap.size()).toBe(2);
            expect(heap.peek()).toEqual(entry("B", 5));
        });

        test("returns the only element in a single-element heap", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 42));

            expect(heap.peek()).toEqual(entry("A", 42));
        });

        test("returns undefined on an empty heap", () => {
            const heap = new BinaryHeap<string>();
            expect(heap.peek()).toBeUndefined();
        });
    });

    describe("size()", () => {
        test("returns zero for an empty heap", () => {
            const heap = new BinaryHeap<number>();

            expect(heap.size()).toBe(0);
        });

        test("tracks size through multiple additions and removals", () => {
            const heap = new BinaryHeap<number>();

            heap.add(entry(1, 10));
            heap.add(entry(2, 20));
            expect(heap.size()).toBe(2);

            heap.add(entry(3, 5));
            expect(heap.size()).toBe(3);

            heap.poll();
            expect(heap.size()).toBe(2);

            heap.poll();
            expect(heap.size()).toBe(1);

            heap.poll();
            expect(heap.size()).toBe(0);
        });
    });

    describe("mixed operations", () => {
        test("maintains heap ordering across interleaved additions and removals", () => {
            const heap = new BinaryHeap<string>();

            heap.add(entry("A", 10));
            heap.add(entry("B", 5));

            expect(heap.poll()).toEqual(entry("B", 5));

            heap.add(entry("C", 2));
            heap.add(entry("D", 8));

            expect(heap.poll()).toEqual(entry("C", 2));
            expect(heap.poll()).toEqual(entry("D", 8));
            expect(heap.poll()).toEqual(entry("A", 10));

            expect(heap.size()).toBe(0);
        });

        test("works with complex generic values", () => {
            type Task = {
                id: number;
                name: string;
            };

            const heap = new BinaryHeap<Task>();

            heap.add(entry({ id: 1, name: "Task A" }, 10));

            heap.add(entry({ id: 2, name: "Task B" }, 1));

            expect(heap.poll()).toEqual({
                id: 2,
                name: "Task B",
                priority: 1,
            });
        });
    });
});
