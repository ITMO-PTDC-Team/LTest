#pragma once

#include <iostream>
#include <unordered_map>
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

  static ExecutionGraph& GetInstance() {
    static ExecutionGraph instance;  // Thread-safe in C++11 and later
    return instance;
  }

  void Seed(unsigned seed) { graph.Seed(seed); }

  // Empties graph events and sets new number of threads.
  void Reset(int nThreads) {
    log() << "Reset Graph: threads=" << nThreads << "\n";

    locationByAddr.clear();

    graph.Reset(nThreads);
    graph.Print(log());
  }

  template <class T>
  int GetOrRegisterLocation(void* addr, T readInitialValue) {
    auto it = locationByAddr.find(addr);
    if (it != locationByAddr.end()) {
      return it->second;
    }
    EventId locationId = graph.AddInitialWriteEvent(readInitialValue());
    locationByAddr.emplace(addr, locationId);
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

  std::unordered_map<void*, int> locationByAddr;
  Graph graph;
};

}  // namespace ltest::wmm
