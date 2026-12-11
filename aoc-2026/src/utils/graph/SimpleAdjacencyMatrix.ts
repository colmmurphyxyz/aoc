import Queue from "yocto-queue";

import type { Graph } from "./graph";

export type Edge = {
    source: number;
    destination: number;
    weight: number;
}

export class SimpleAdjacencyMatrix implements Graph<number, Edge> {
    public readonly size: number;
    private adjacency: number[][];

    constructor(size: number) {
        this.size = size;
        this.adjacency = Array.from({ length: this.size }, () => Array(this.size).fill(0));
    }

    addVertex(v: number): void {
        throw new Error("Method not implemented.");
    }

    hasVertex(v: number): boolean {
        throw new Error("Method not implemented.");
    }

    removeVertex(v: number): void {
        throw new Error("Method not implemented.");
    }

    addEdge(e: Edge): void {
        this.adjacency[e.destination][e.source] = e.weight;
        this.adjacency[e.source][e.destination] = e.weight;
    }

    hasEdge(e: Edge): boolean {
        return this.adjacency[e.source][e.destination] !== 0;
    }
    
    getOutboundEdges(v: number): Edge[] {
        const edges: Edge[] = [];
        for (let i = 0; i < this.size; i++) {
            const weight = this.adjacency[v][i]
            if (weight !== 0) {
                edges.push({source: v, destination: i, weight});
            }
        }

        return edges;
    }

    removeEdge(e: Edge): void {
        this.adjacency[e.source][e.destination] = 0;
        this.adjacency[e.destination][e.source] = 0;
    }

    adjacent(v: number): number[] {
        const adjacent: number[] = [];
        for (let i = 0; i < this.size; i++) {
            if ((this.adjacency[v][i]! += 0)) {
                adjacent.push(i);
            }
        }

        return adjacent;
    }

    degree(v: number): number {
        let count = 0;
        for (let i = 0; i < this.size; i++) {
            if ((this.adjacency[v][i]! !== 0)) {
                count += 1;
            }
        }
        return count;
    }

    bfs(start: number): Array<{ vertex: number; distance: number }> {
        const seen = new Set<number>([start]);
        const searchResult: Array<{ vertex: number; distance: number }> = [];
        const queue = new Queue<{ v: number; dist: number }>();
        for (const e of this.getOutboundEdges(start)) {
            queue.enqueue({ v: e.destination, dist: 1 });
        }
        while (queue.size > 0) {
            const n = queue.dequeue()!;
            if (seen.has(n.v)) {
                continue;
            }
            seen.add(n.v);
            searchResult.push({ vertex: n.v, distance: n.dist });

            for (const e of this.getOutboundEdges(n.v)) {
                queue.enqueue({ v: e.destination, dist: n.dist + e.weight });
            }
        }

        return searchResult;
    }
}
