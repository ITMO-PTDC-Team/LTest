#include "include/wmm_runtime.h"

#include <atomic>
#include <cassert>
#include <cstdlib>
#include <cstring>
#include <type_traits>
#include <vector>

#include "include/lib.h"
#include "include/scheduler.h"
#include "include/wmm/wmm.h"

using ltest::GetActiveStrategy;
using ltest::this_coro;
using ltest::this_thread_id;
using ltest::wmm::AtomicRmwOp;
using ltest::wmm::WmmUtils;

namespace {

template <typename T>
struct CandidateStorage {
  bool use_graph = false;
  std::vector<typename ltest::wmm::Graph::template ReadCandidate<T>> graph;
  std::vector<T> direct;
};

template <typename T>
CandidateStorage<T>& GetCandidateStorageForThread(int thread_id) {
  static std::vector<CandidateStorage<T>> storage;
  if (thread_id < 0) {
    thread_id = 0;
  }
  if (storage.size() <= static_cast<size_t>(thread_id)) {
    storage.resize(thread_id + 1);
  }
  return storage[thread_id];
}

template <typename T>
int LoadCandidatesImpl(void* addr, int order);

template <typename T>
T ApplyLoadImpl(int choice_index);

template <typename T>
int GetLocationId(void* addr) {
  auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
  return graph.GetOrRegisterLocation(addr, [addr] {
    return __atomic_load_n(static_cast<T*>(addr), __ATOMIC_RELAXED);
  });
}

template <typename T>
T LoadImpl(void* addr, int order) {
  int candidates_count = LoadCandidatesImpl<T>(addr, order);
  int choice_index = __ltest_wmm_choice(candidates_count);
  return ApplyLoadImpl<T>(choice_index);
}

template <typename T>
int LoadCandidatesImpl(void* addr, int order) {
  auto& storage = GetCandidateStorageForThread<T>(this_thread_id);
  storage.graph.clear();
  storage.direct.clear();

  if (!ltest::wmm::wmm_enabled || !this_coro) {
    // read the real atomic directly
    auto* atom = reinterpret_cast<std::atomic<T>*>(addr);
    storage.direct.push_back(
        atom->load(static_cast<std::memory_order>(order)));
    log() << "[WMM][candidates][direct] thread=" << this_thread_id
        << " addr=" << addr << " order=" << order
        << " count=" << storage.direct.size()
        << " value0=" << storage.direct.front() << "\n";
    storage.use_graph = false;
    return static_cast<int>(storage.direct.size());
  }

  auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
  int location_id = GetLocationId<T>(addr);
  storage.graph = graph.LoadCandidates<T>(
      location_id,
      this_thread_id,
      WmmUtils::OrderFromStd(static_cast<std::memory_order>(order)));
  storage.use_graph = true;
  assert(!storage.graph.empty() && "WMM graph returned no read candidates");

  log() << "[WMM][candidates][graph] thread=" << this_thread_id
        << " loc=" << location_id << " addr=" << addr << " order="
        << order << " count=" << storage.graph.size() << "\n";
  for (size_t i = 0; i < storage.graph.size(); ++i) {
    const auto& c = storage.graph[i];
    log() << "  [" << i << "] value=" << c.value
          << " write=" << c.write_event->AsString()
          << " read=" << c.read_event->AsString() << "\n";
  }

  return static_cast<int>(storage.graph.size());
}

template <typename T>
T ApplyLoadImpl(int choice_index) {
  auto& storage = GetCandidateStorageForThread<T>(this_thread_id);
  if (storage.use_graph) {
    if (choice_index < 0 ||
        static_cast<size_t>(choice_index) >= storage.graph.size()) {
      choice_index = 0;
    }
    auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
    T value = graph.ApplyReadCandidate<T>(storage.graph[choice_index]);
    storage.graph.clear();
    storage.use_graph = false;
    return value;
  }

  if (storage.direct.empty()) {
    return T{};
  }
  if (choice_index < 0 ||
      static_cast<size_t>(choice_index) >= storage.direct.size()) {
    choice_index = 0;
  }
  T value = storage.direct[choice_index];
  storage.direct.clear();
  storage.use_graph = false;
  return value;
}

template <typename T>
void StoreImpl(void* addr, int order, T value) {
  if (ltest::wmm::wmm_enabled && this_coro) {
    auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
    int location_id = GetLocationId<T>(addr);
    graph.Store<T>(
        location_id,
        this_thread_id,
        WmmUtils::OrderFromStd(static_cast<std::memory_order>(order)),
        value);
    return;
  }
  auto* atom = reinterpret_cast<std::atomic<T>*>(addr);
  atom->store(value, static_cast<std::memory_order>(order));
}

template <typename T>
bool CmpXchgImpl(void* addr, void* expected, T desired, int success_order,
                 int failure_order, bool is_weak) {
  T expected_value;
  std::memcpy(&expected_value, expected, sizeof(expected_value));
  const auto success_mo = static_cast<std::memory_order>(success_order);
  const auto failure_mo = static_cast<std::memory_order>(failure_order);
  bool success;
  if (ltest::wmm::wmm_enabled && this_coro) {
    auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
    int location_id = GetLocationId<T>(addr);
    const auto result = graph.ReadModifyWrite<T>(
        location_id, this_thread_id, &expected_value, desired,
        WmmUtils::OrderFromStd(success_mo), WmmUtils::OrderFromStd(failure_mo));
    success = result.first;
  } else {
    auto* atom = reinterpret_cast<std::atomic<T>*>(addr);
    success = is_weak ? atom->compare_exchange_weak(expected_value, desired,
                                                    success_mo, failure_mo)
                      : atom->compare_exchange_strong(expected_value, desired,
                                                      success_mo, failure_mo);
  }

  if (!success) {
    std::memcpy(expected, &expected_value, sizeof(expected_value));
  }
  return success;
}

template <typename T>
T AtomicRmwImpl(void* addr, int order, AtomicRmwOp op, T operand) {
  auto order_mo = static_cast<std::memory_order>(order);
  if (ltest::wmm::wmm_enabled && this_coro) {
    auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
    int location_id = GetLocationId<T>(addr);
    return graph.UnconditionalReadModifyWrite(
        location_id, this_thread_id, op, operand,
        WmmUtils::OrderFromStd(order_mo));
  }

  auto* atom = static_cast<std::atomic<T>*>(addr);
  using U = std::make_unsigned_t<T>;
  switch (op) {
    case AtomicRmwOp::FetchAdd:
      return atom->fetch_add(operand, order_mo);
    case AtomicRmwOp::FetchSub:
      return atom->fetch_sub(operand, order_mo);
    case AtomicRmwOp::FetchAnd:
      return atom->fetch_and(operand, order_mo);
    case AtomicRmwOp::FetchOr:
      return atom->fetch_or(operand, order_mo);
    case AtomicRmwOp::FetchXor:
      return atom->fetch_xor(operand, order_mo);
    case AtomicRmwOp::Exchange:
      return atom->exchange(operand, order_mo);
    case AtomicRmwOp::FetchMax:
      return __atomic_fetch_max(static_cast<T*>(addr), operand, order);
    case AtomicRmwOp::FetchMin:
      return __atomic_fetch_min(static_cast<T*>(addr), operand, order);
    case AtomicRmwOp::FetchUMax:
      return __atomic_fetch_max(static_cast<U*>(addr), operand, order);
    case AtomicRmwOp::FetchUMin:
      return __atomic_fetch_min(static_cast<U*>(addr), operand, order);
    default:
      std::abort();
  }
}

}  // namespace

// The generated hooks carry value bits as uint64_t. The suffix determines the
// type used for the atomic operation, and the caller truncates the result.
extern "C" uint64_t __ltest_wmm_load_i1(void* addr, int order) {
  return static_cast<uint64_t>(LoadImpl<bool>(addr, order));
}

extern "C" uint64_t __ltest_wmm_load_i8(void* addr, int order) {
  return static_cast<uint64_t>(LoadImpl<int8_t>(addr, order));
}

extern "C" uint64_t __ltest_wmm_load_i16(void* addr, int order) {
  return static_cast<uint64_t>(LoadImpl<int16_t>(addr, order));
}

extern "C" uint64_t __ltest_wmm_load_i32(void* addr, int order) {
  return static_cast<uint64_t>(LoadImpl<int32_t>(addr, order));
}

extern "C" uint64_t __ltest_wmm_load_i64(void* addr, int order) {
  return static_cast<uint64_t>(LoadImpl<int64_t>(addr, order));
}

extern "C" int __ltest_wmm_load_candidates_i1(void* addr, int order) {
  return LoadCandidatesImpl<bool>(addr, order);
}

extern "C" int __ltest_wmm_load_candidates_i8(void* addr, int order) {
  return LoadCandidatesImpl<int8_t>(addr, order);
}

extern "C" int __ltest_wmm_load_candidates_i16(void* addr, int order) {
  return LoadCandidatesImpl<int16_t>(addr, order);
}

extern "C" int __ltest_wmm_load_candidates_i32(void* addr, int order) {
  return LoadCandidatesImpl<int32_t>(addr, order);
}

extern "C" int __ltest_wmm_load_candidates_i64(void* addr, int order) {
  return LoadCandidatesImpl<int64_t>(addr, order);
}

extern "C" bool __ltest_wmm_load_apply_i1(int choice_index) {
  return ApplyLoadImpl<bool>(choice_index);
}

extern "C" int8_t __ltest_wmm_load_apply_i8(int choice_index) {
  return ApplyLoadImpl<int8_t>(choice_index);
}

extern "C" int16_t __ltest_wmm_load_apply_i16(int choice_index) {
  return ApplyLoadImpl<int16_t>(choice_index);
}

extern "C" int32_t __ltest_wmm_load_apply_i32(int choice_index) {
  return ApplyLoadImpl<int32_t>(choice_index);
}

extern "C" int64_t __ltest_wmm_load_apply_i64(int choice_index) {
  return ApplyLoadImpl<int64_t>(choice_index);
}


extern "C" void __ltest_wmm_store_i1(void* addr, int order, uint64_t value) {
  StoreImpl<bool>(addr, order, static_cast<bool>(value));
}

extern "C" void __ltest_wmm_store_i8(void* addr, int order, uint64_t value) {
  StoreImpl<int8_t>(addr, order, static_cast<int8_t>(value));
}

extern "C" void __ltest_wmm_store_i16(void* addr, int order, uint64_t value) {
  StoreImpl<int16_t>(addr, order, static_cast<int16_t>(value));
}

extern "C" void __ltest_wmm_store_i32(void* addr, int order, uint64_t value) {
  StoreImpl<int32_t>(addr, order, static_cast<int32_t>(value));
}

extern "C" void __ltest_wmm_store_i64(void* addr, int order, uint64_t value) {
  StoreImpl<int64_t>(addr, order, static_cast<int64_t>(value));
}

extern "C" uint64_t __ltest_wmm_cmpxchg_i1(
    void* addr, void* expected, uint64_t desired, int success_order,
    int failure_order, uint64_t is_weak) {
  return CmpXchgImpl<bool>(
      addr, expected, static_cast<bool>(desired), success_order, failure_order,
      static_cast<bool>(is_weak));
}

extern "C" uint64_t __ltest_wmm_cmpxchg_i8(
    void* addr, void* expected, uint64_t desired, int success_order,
    int failure_order, uint64_t is_weak) {
  return CmpXchgImpl<int8_t>(
      addr, expected, static_cast<int8_t>(desired), success_order, failure_order,
      static_cast<bool>(is_weak));
}

extern "C" uint64_t __ltest_wmm_cmpxchg_i16(
    void* addr, void* expected, uint64_t desired, int success_order,
    int failure_order, uint64_t is_weak) {
  return CmpXchgImpl<int16_t>(
      addr, expected, static_cast<int16_t>(desired), success_order, failure_order,
      static_cast<bool>(is_weak));
}

extern "C" uint64_t __ltest_wmm_cmpxchg_i32(
    void* addr, void* expected, uint64_t desired, int success_order,
    int failure_order, uint64_t is_weak) {
  return CmpXchgImpl<int32_t>(
      addr, expected, static_cast<int32_t>(desired), success_order, failure_order,
      static_cast<bool>(is_weak));
}

extern "C" uint64_t __ltest_wmm_cmpxchg_i64(
    void* addr, void* expected, uint64_t desired, int success_order,
    int failure_order, uint64_t is_weak) {
  return CmpXchgImpl<int64_t>(
      addr, expected, static_cast<int64_t>(desired), success_order, failure_order,
      static_cast<bool>(is_weak));
}

extern "C" uint64_t __ltest_wmm_rmw_i8(
    void* addr, int order, AtomicRmwOp op, uint64_t operand) {
  return static_cast<uint64_t>(
      AtomicRmwImpl<int8_t>(addr, order, op, static_cast<int8_t>(operand)));
}

extern "C" uint64_t __ltest_wmm_rmw_i16(
    void* addr, int order, AtomicRmwOp op, uint64_t operand) {
  return static_cast<uint64_t>(
      AtomicRmwImpl<int16_t>(addr, order, op, static_cast<int16_t>(operand)));
}

extern "C" uint64_t __ltest_wmm_rmw_i32(
    void* addr, int order, AtomicRmwOp op, uint64_t operand) {
  return static_cast<uint64_t>(
      AtomicRmwImpl<int32_t>(addr, order, op, static_cast<int32_t>(operand)));
}

extern "C" uint64_t __ltest_wmm_rmw_i64(
    void* addr, int order, AtomicRmwOp op, uint64_t operand) {
  return static_cast<uint64_t>(
      AtomicRmwImpl<int64_t>(addr, order, op, static_cast<int64_t>(operand)));
}

extern "C" int __ltest_wmm_choice(int candidates_count) {
  // this is the only place where we give choice to the strategy
  auto* strategy = GetActiveStrategy();
  if (!strategy || candidates_count <= 0) {
    return 0;
  }
  if (candidates_count == 1) {
    return 0;
  }
  return static_cast<int>(strategy->ChooseCandidate(
      static_cast<size_t>(candidates_count)));
}
