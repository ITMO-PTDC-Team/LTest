#pragma once

#include <cstddef>
#include <cstdint>

namespace ltest {

struct BlockState {
  std::intptr_t addr;  // The address of the tracking variable
  long value;
};

// Owned by a coroutine; queues refer to this registration while it waits.
struct WaitRegistration {
  BlockState state{};
  int operation = 0;
  std::size_t sequence = 0;
  bool timed_pending = false;
  bool timed_out = false;
  bool queued = false;
};

}  // namespace ltest
