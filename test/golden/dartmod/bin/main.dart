import 'package:dartmod/dartmod.dart';

void main() {
  final Store s = MemoryStore();
  s.save('a', 1);
  print(s.load('a'));
}
