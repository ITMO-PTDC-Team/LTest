#pragma once

#include <algorithm>
#include <cstdint>
#include <iostream>
#include <map>
#include <optional>
#include <type_traits>
#include <unordered_map>
#include <utility>
#include <vector>

#include "../logger.h"
#include "common.h"
#include "graph.h"

namespace ltest::wmm {

extern bool wmm_enabled;

class ExecutionGraph {
 public:
  ExecutionGraph(const ExecutionGraph&) = delete;
  ExecutionGraph& operator=(const ExecutionGraph&) = delete;
  ExecutionGraph(ExecutionGraph&&) = delete;
  ExecutionGraph& operator=(ExecutionGraph&&) = delete;

  static ExecutionGraph& GetInstance();

  void Seed(unsigned seed) { graph.Seed(seed); }

  // Empties graph events and sets new number of threads.
  void Reset(int nThreads);

  void OnThreadCreated(int parentThreadId, int childThreadId) {
    SchedCtxGuard guard;
    graph.OnThreadCreated(parentThreadId, childThreadId);
  }

  void OnThreadJoined(int threadId, int joinedThreadId) {
    SchedCtxGuard guard;
    graph.OnThreadJoined(threadId, joinedThreadId);
  }

  std::optional<int> FindLocation(void* addr, size_t size) const {
    auto it = locationByAddr.find(reinterpret_cast<uintptr_t>(addr));
    if (it == locationByAddr.end() || it->second.size != size) {
      return std::nullopt;
    }
    return it->second.id;
  }

  void ForgetStorage(uintptr_t addr, uint64_t size) {
    auto first = locationByAddr.lower_bound(addr);
    auto last = first;
    while (last != locationByAddr.end() && last->first - addr < size) {
      ++last;
    }
    locationByAddr.erase(first, last);
  }

  void FreeStorage(void* addr) {
    const auto start = reinterpret_cast<uintptr_t>(addr);
    auto it = heapSizes.find(start);
    if (it != heapSizes.end()) {
      ForgetStorage(start, it->second);
      heapSizes.erase(it);
    }
  }

  void AllocateStorage(void* addr, uint64_t size, void* previous) {
    const auto start = reinterpret_cast<uintptr_t>(addr);
    const auto old = reinterpret_cast<uintptr_t>(previous);
    auto it = heapSizes.find(old);
    if (it == heapSizes.end()) {
      if (start != old) {
        ForgetStorage(start, size);
      }
    } else {
      const auto oldSize = it->second;
      const auto retained = std::min(oldSize, size);
      if (start != old) {
        ForgetStorage(start, size);
        // Relocate the mappings for the bytes kept by realloc.
        auto loc = locationByAddr.lower_bound(old);
        while (loc != locationByAddr.end() && loc->first - old < retained) {
          auto field = locationByAddr.extract(loc++);
          field.key() = start + (field.key() - old);
          locationByAddr.insert(std::move(field));
        }
      } else {
        ForgetStorage(start + retained, size - retained);
      }
      ForgetStorage(old + retained, oldSize - retained);
      heapSizes.erase(it);
    }
    heapSizes[start] = size;
  }

  template <class T>
  int GetOrRegisterLocation(void* addr, T readInitialValue) {
    constexpr size_t size = sizeof(std::invoke_result_t<T>);
    if (auto location = FindLocation(addr, size)) {
      return *location;
    }
    EventId locationId = graph.AddInitialWriteEvent(readInitialValue());
    const auto key = reinterpret_cast<uintptr_t>(addr);
    locationByAddr.insert_or_assign(key, Location{locationId, size});
    return locationId;
  }

  // all consistent read-from candidates for the requested load
  template <class T>
  std::vector<typename Graph::template ReadCandidate<T>> LoadCandidates(
      int location, int threadId, MemoryOrder order) {
    log() << "Load candidates: loc-" << location << ", thread=" << threadId
          << ", order=" << WmmUtils::OrderToString(order) << "\n";
    auto candidates = graph.GetReadFromCandidates<T>(location, threadId, order);

    graph.Print(log());
    return candidates;
  }

  // applies chosen candidate and returns the read value
  template <class T>
  T ApplyReadCandidate(
      const typename Graph::template ReadCandidate<T>& candidate) {
    log() << "Apply read candidate: loc-" << candidate.read_event->location
          << ", thread=" << candidate.read_event->threadId << "\n";
    T readValue = graph.ApplyReadCandidate<T>(candidate);
    graph.Print(log());
    return readValue;
  }

  template <class T>
  void Store(int location, int threadId, MemoryOrder order, T value) {
    SchedCtxGuard guard;
    log() << "Store: loc-" << location << ", thread=" << threadId
          << ", order=" << WmmUtils::OrderToString(order) << ", value=" << value
          << "\n";
    graph.AddWriteEvent(location, threadId, order, value);

    graph.Print(log());
  }

  template <class T>
  std::pair<bool, T> ReadModifyWrite(int location, int threadId, T* expected,
                                     T desired, MemoryOrder success,
                                     MemoryOrder failure) {
    SchedCtxGuard guard;
    log() << "RMW CAS: loc-" << location << ", thread=" << threadId
          << ", expected=" << *expected << ", desired=" << desired
          << ", success=" << WmmUtils::OrderToString(success)
          << ", failure=" << WmmUtils::OrderToString(failure) << "\n";
    auto rmwResult = graph.AddRMWEvent<T>(location, threadId, expected, desired,
                                          success, failure);
    graph.Print(log());
    log() << "RMW result: " << (rmwResult.first ? "MODIFY" : "READ")
          << ", value=" << rmwResult.second << "\n";
    return rmwResult;
  }

  /// Exchange / fetch_* : returns the value read (old) before the write.
  template <class T>
  T UnconditionalReadModifyWrite(int location, int threadId, AtomicRmwOp op,
                                 T operand, MemoryOrder order) {
    SchedCtxGuard guard;
    log() << "RMW " << WmmUtils::AtomicRmwOpToString(op) << ": loc-" << location
          << ", thread=" << threadId << ", operand=" << operand
          << ", order=" << WmmUtils::OrderToString(order) << "\n";
    T oldValue = graph.AddUnconditionalRMWEvent<T>(location, threadId, op,
                                                   operand, order);
    graph.Print(log());
    log() << "RMW old value read: " << oldValue << "\n";
    return oldValue;
  }

 private:
  ExecutionGraph() = default;
  ~ExecutionGraph() = default;

  struct Location {
    int id;
    size_t size;
  };
  std::map<uintptr_t, Location> locationByAddr;
  std::unordered_map<uintptr_t, uint64_t> heapSizes;
  Graph graph;
};

}  // namespace ltest::wmm
