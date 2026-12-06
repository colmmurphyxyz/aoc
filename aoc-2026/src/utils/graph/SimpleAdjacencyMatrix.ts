import Queue from "yocto-queue";

import type { Edge, Graph, Vertex } from "./graph";

export class SimpleAdjacencyMatrix<W extends number> implements Graph<number, W> {
    public readonly size: number;
    private adjacency: number[][];

    constructor(size: number) {
        this.size = size;
        this.adjacency = Array.from({ length: this.size }, () => Array(this.size).fill(0));
    }

    addVertex(v: Vertex<number>): void {
        throw new Error("Method not implemented.");
    }

    hasVertex(v: Vertex<number>): boolean {
        throw new Error("Method not implemented.");
    }

    removeVertex(v: Vertex<number>): void {
        throw new Error("Method not implemented.");
    }

    getVertex(data: number): Vertex<number> | undefined {
        throw new Error("Method not implemented.");
    }

    addEdge(e: Edge<number, W>): void {
        this.adjacency[e.destination.data][e.source.data] = e.weight;
        this.adjacency[e.source.data][e.destination.data] = e.weight;
    }

    hasEdge(e: Edge<number, W>): boolean {
        return this.adjacency[e.source.data][e.destination.data] !== 0;
    }

    removeEdge(e: Edge<number, W>): void {
        this.adjacency[e.source.data][e.destination.data] = 0;
        this.adjacency[e.destination.data][e.source.data] = 0;
    }

    adjacent(v: Vertex<number>): Vertex<number>[] {
        const adjacent: Vertex<number>[] = [];
        for (let i = 0; i < this.size; i++) {
            if ((this.adjacency[v.data][i]! += 0)) {
                adjacent.push({ data: i });
            }
        }

        return adjacent;
    }

    degree(v: Vertex<number>): number {
        let count = 0;
        for (let i = 0; i < this.size; i++) {
            if ((this.adjacency[v.data][i]! += 0)) {
                count += 1;
            }
        }
        return count;
    }

    bfs(start: number): Array<{ vertex: number; distance: number }> {
        const seen = new Set<number>([start]);
        const searchResult: Array<{ vertex: number; distance: number }> = [];
        const queue = new Queue<{ v: number; dist: number }>();
        for (const a of this.adjacent({ data: start })) {
            queue.enqueue({ v: a.data, dist: 0 });
        }
        while (queue.size > 0) {
            const n = queue.dequeue()!;
            if (seen.has(n.v)) {
                continue;
            }
            seen.add(n.v);
            searchResult.push({ vertex: n.v, distance: n.dist + 1 });

            for (const a of this.adjacent({ data: n.v })) {
                queue.enqueue({ v: a.data, dist: n.dist + 1 });
            }
        }

        return searchResult;
    }
}
