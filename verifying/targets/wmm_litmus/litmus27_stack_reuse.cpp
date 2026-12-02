#include <atomic>
#include <cassert>
#include <cstdint>

#include "storage_reuse.h"

[[gnu::noinline]] static int ReadLocal(int initial, std::uintptr_t& address) {
  alignas(std::atomic_ref<int>::required_alignment) int value;
  Initialize(value, initial);
  address = reinterpret_cast<std::uintptr_t>(&value);
  return std::atomic_ref(value).load(std::memory_order_relaxed);
}

int main() {
  std::uintptr_t first, second;
  assert(ReadLocal(1, first) == 1);
  assert(ReadLocal(2, second) == 2);
  assert(first == second);
}
