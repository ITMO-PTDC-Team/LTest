#pragma once

#include <cstddef>
#include <cstdint>

namespace ltest {

struct BlockState {
  std::intptr_t addr;  // The address of the tracking variable
  long value;

  // Futex waits compare only the low 32 bits of both operands.
  bool CanBeBlocked() const {
    return *reinterpret_cast<const std::uint32_t*>(addr) ==
           static_cast<std::uint32_t>(value);
  }
};

// Owned by a coroutine; queues refer to this registration while it waits.
struct WaitRegistration {
  BlockState state{};
  int operation = 0;
  std::size_t sequence = 0;
  bool timed_pending = false;
  bool timed_out = false;
};

}  // namespace ltest
