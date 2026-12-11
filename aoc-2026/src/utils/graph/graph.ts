export interface Graph<V, E> {
    addVertex(v: V): void;
    hasVertex(v: V): boolean;
    removeVertex(v: V): void;
    addEdge(e: E): void;
    hasEdge(e: E): boolean;
    getOutboundEdges(v: V): E[];
    removeEdge(e: E): void;
    adjacent(v: V): V[];
    degree(v: V): number;
}
