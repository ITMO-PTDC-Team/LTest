#include <atomic>
#include <cassert>
#include <cstdint>

#include "storage_reuse.h"

// Adapted from Miri's test for heap address reuse.
// https://github.com/rust-lang/miri/blob/master/tests/pass/address-reuse.rs
int main() {
  auto* first = MakeCell(1);
  const auto address = reinterpret_cast<std::uintptr_t>(first);
  assert(std::atomic_ref(first->value).load(std::memory_order_relaxed) == 1);
  DeleteCell(first);

  auto* second = MakeCell(2);
  assert(reinterpret_cast<std::uintptr_t>(second) == address);
  assert(std::atomic_ref(second->value).load(std::memory_order_relaxed) == 2);
  DeleteCell(second);
}
