export const getOrDefault = <K, V, DefaultType = V>(
    map: Map<K, V>,
    key: K,
    def: DefaultType,
): V | DefaultType => {
    if (map.has(key)) {
        return map.get(key)!;
    } else {
        return def;
    }
};
