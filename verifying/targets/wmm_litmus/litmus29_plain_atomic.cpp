#include <atomic>
#include <cassert>

[[gnu::noinline]] int ReadPlain(const int& value) { return value; }
[[gnu::noinline]] void WritePlain(int& value, int next) { value = next; }

int main() {
  alignas(std::atomic_ref<int>::required_alignment) int value = 0;
  std::atomic_ref(value).store(7, std::memory_order_relaxed);
  assert(ReadPlain(value) == 7);

  WritePlain(value, 9);
  assert(std::atomic_ref(value).load(std::memory_order_relaxed) == 9);
}
