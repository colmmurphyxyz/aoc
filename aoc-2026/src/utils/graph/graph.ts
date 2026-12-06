export type Vertex<T> = {
    data: T;
};

export type Edge<T, W> = {
    source: Vertex<T>;
    destination: Vertex<T>;
    weight: W;
};

export interface Graph<T, W> {
    addVertex(v: Vertex<T>): void;
    hasVertex(v: Vertex<T>): boolean;
    removeVertex(v: Vertex<T>): void;
    getVertex(data: T): Vertex<T> | undefined;
    addEdge(e: Edge<T, W>): void;
    hasEdge(e: Edge<T, W>): boolean;
    removeEdge(e: Edge<T, W>): void;
    adjacent(v: Vertex<T>): Vertex<T>[];
    degree(v: Vertex<T>): number;
}
