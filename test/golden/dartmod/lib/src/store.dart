/// Where records go.
abstract class Store {
  /// Persists [value] under [key].
  void save(String key, int value);

  int? load(String key);
}
