export type PQEntry<T> = T & {
    priority: number;
};
export interface PriorityQueue<T> {
    add(item: PQEntry<T>): void;
    poll(): PQEntry<T> | undefined;
    peek(): PQEntry<T> | undefined;
    size(): number;
}
