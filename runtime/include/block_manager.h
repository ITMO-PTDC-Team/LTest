#pragma once
#include <algorithm>
#include <cassert>
#include <cstdint>
#include <deque>
#include <limits>
#include <unordered_map>

#include "block_state.h"
#include "coro_ctx_guard.h"

namespace ltest {

struct BlockManager {
  // Maps a memory address to registrations waiting on it.
  // TODO(kmitkin): due to usage in as_atomic functions rewrite to custom hash
  // table & linked list
  std::unordered_map<std::uintptr_t, std::deque<WaitRegistration *>> queues;
  // Pending finite waiters also stay in address queues for notifications.
  std::deque<WaitRegistration *> timed_waiters;

  void BlockOn(WaitRegistration &wait, const BlockState &state, int operation,
               bool timed) noexcept {
    SchedCtxGuard guard;
    assert(!wait.timed_pending);
    if (wait.queued) RemoveWait(wait, false);
    wait.state = state;
    wait.operation = operation;
    wait.timed_out = false;
    queues[state.addr].push_back(&wait);
    if (timed) {
      timed_waiters.push_back(&wait);
      ++wait.sequence;
    }
    wait.queued = true;
    wait.timed_pending = timed;
  }

  bool IsBlocked(const WaitRegistration &wait) const { return wait.queued; }

  void CancelWait(WaitRegistration &wait) {
    if (!wait.queued) return;
    SchedCtxGuard guard;
    RemoveWait(wait, false);
  }

  std::size_t RequeueOn(std::intptr_t source, std::intptr_t destination,
                        std::size_t max_wakes, std::size_t max_requeues) {
    SchedCtxGuard guard;
    const auto woken = UnblockOn(source, max_wakes);
    auto it = queues.find(source);
    if (it == queues.end()) return woken;

    auto &from = it->second;
    const auto moved = std::min(max_requeues, from.size());
    if (source == destination || moved == 0) return woken + moved;

    // Inserting a queue may rehash the map, but references stay valid.
    auto &to = queues[destination];
    for (std::size_t i = 0; i < moved; ++i) {
      auto *wait = from.front();
      to.push_back(wait);
      from.pop_front();
      wait->state.addr = destination;
    }
    return woken + moved;
  }

  std::size_t UnblockOn(std::intptr_t addr, std::size_t max_wakes) {
    SchedCtxGuard guard;
    auto it = queues.find(addr);
    if (it == queues.end()) return 0;
    auto &queue = it->second;
    std::size_t wakes = 0;
    for (; wakes < max_wakes && !queue.empty(); ++wakes) {
      auto *wait = queue.front();
      queue.pop_front();
      CompleteWait(*wait, false);
    }
    return wakes;
  }

  bool Expire(WaitRegistration &wait) {
    SchedCtxGuard guard;
    if (!wait.timed_pending) return false;
    RemoveWait(wait, true);
    return true;
  }

  bool HasTimedWait() const {
    SchedCtxGuard guard;
    return !timed_waiters.empty();
  }

  void UnblockAllOn(std::intptr_t addr) {
    UnblockOn(addr, std::numeric_limits<std::size_t>::max());
  }

  void UnblockAll() {
    SchedCtxGuard guard;
    while (!timed_waiters.empty()) CompleteWait(*timed_waiters.front(), false);
    for (const auto &[addr, queue] : queues)
      for (auto *wait : queue) wait->queued = false;
    queues.clear();
  }

 private:
  void RemoveWait(WaitRegistration &wait, bool timed_out) {
    auto &queue = queues.at(wait.state.addr);
    const auto it = std::find(queue.begin(), queue.end(), &wait);
    assert(it != queue.end());
    queue.erase(it);
    CompleteWait(wait, timed_out);
  }

  void CompleteWait(WaitRegistration &wait, bool timed_out) {
    wait.queued = false;
    if (!wait.timed_pending) return;
    const auto it =
        std::find(timed_waiters.begin(), timed_waiters.end(), &wait);
    assert(it != timed_waiters.end());
    timed_waiters.erase(it);
    wait.timed_pending = false;
    wait.timed_out = timed_out;
  }
};

inline BlockManager block_manager;

}  // namespace ltest
