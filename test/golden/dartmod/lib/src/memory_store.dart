import 'store.dart';
import 'util.dart';

/// A [Store] held in memory. Keys pass through normalize before use.
class MemoryStore implements Store {
  final Map<String, int> _data = {};

  @override
  void save(String key, int value) {
    _data[normalize(key)] = value;
  }

  @override
  int? load(String key) => _data[normalize(key)];
}
