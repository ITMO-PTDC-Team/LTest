#include "include/wmm_runtime.h"

#include <atomic>
#include <cstdlib>
#include <cstring>
#include <type_traits>

#include "include/coro_ctx_guard.h"
#include "include/lib.h"
#include "include/wmm/wmm.h"

using ltest::log;
using ltest::this_coro;
using ltest::this_thread_id;
using ltest::wmm::AtomicRmwOp;
using ltest::wmm::MemoryOrder;
using ltest::wmm::WmmUtils;
using ltest::wmm::kPlainAccess;

uint32_t ltest::wmm::ReadFutexWord(void* addr) {
  if (wmm_enabled && this_coro) {
    if (auto word =
            ExecutionGraph::GetInstance().ReadFutexWord(addr, this_thread_id)) {
      return *word;
    }
  }
  return __atomic_load_n(static_cast<uint32_t*>(addr), __ATOMIC_RELAXED);
}

void ltest::wmm::PublishFutexWord(void* addr) {
  if (wmm_enabled && this_coro) {
    ExecutionGraph::GetInstance().PublishFutexWord(addr, this_thread_id);
  }
}

namespace {

bool CanTrackStorage() {
  return ltest::ltest_coro_ctx && ltest::wmm::wmm_enabled;
}

bool CanModelAccess() {
  return ltest::wmm::wmm_enabled && this_coro;
}

template <typename T>
int GetLocationId(void* addr) {
  auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
  return graph.GetOrRegisterLocation(addr, [addr] {
    return __atomic_load_n(static_cast<T*>(addr), __ATOMIC_RELAXED);
  });
}

template <typename T>
T LoadFromGraph(int location_id, int order) {
  auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
  const auto memory_order = order == kPlainAccess
                                ? MemoryOrder::Plain
                                : WmmUtils::OrderFromStd(
                                      static_cast<std::memory_order>(order));
  return graph.Load<T>(location_id, this_thread_id, memory_order);
}

template <typename T>
T LoadImpl(void* addr, int order) {
  if (order == kPlainAccess) {
    if (CanModelAccess()) {
      ltest::SchedCtxGuard guard;
      auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
      if (auto location = graph.FindLocation(addr, sizeof(T))) {
        return LoadFromGraph<T>(*location, order);
      }
    }
    T value;
    std::memcpy(&value, addr, sizeof(value));
    return value;
  }
  if (!CanModelAccess()) {
    auto* atom = static_cast<std::atomic<T>*>(addr);
    return atom->load(static_cast<std::memory_order>(order));
  }
  ltest::SchedCtxGuard guard;
  return LoadFromGraph<T>(GetLocationId<T>(addr), order);
}

template <typename T>
void StoreImpl(void* addr, int order, T value) {
  if (order == kPlainAccess) {
    if (CanModelAccess()) {
      ltest::SchedCtxGuard guard;
      auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
      if (auto location = graph.FindLocation(addr, sizeof(T))) {
        graph.Store(*location, this_thread_id, MemoryOrder::Plain, value);
      }
    }
    std::memcpy(addr, &value, sizeof(value));
    return;
  }
  if (CanModelAccess()) {
    ltest::SchedCtxGuard guard;
    auto& graph = ltest::wmm::ExecutionGraph::GetInstance();
    int location_id = GetLocationId<T>(addr);
    graph.Store(
        location_id,
        this_thread_id,
        WmmUtils::OrderFromStd(static_cast<std::memory_order>(order)),
        value);
    return;
  }
  auto* atom = static_cast<std::atomic<T>*>(addr);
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
  if (CanModelAccess()) {
    ltest::SchedCtxGuard guard;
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
  if (CanModelAccess()) {
    ltest::SchedCtxGuard guard;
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

ltest::wmm::ExecutionGraph& ltest::wmm::ExecutionGraph::GetInstance() {
  static ExecutionGraph instance;
  return instance;
}

void ltest::wmm::ExecutionGraph::Reset(int nThreads) {
  log() << "Reset Graph: threads=" << nThreads << "\n";
  locationByAddr.clear();
  heapSizes.clear();
  futexVisibility.clear();
  graph.Reset(nThreads);
  graph.Print(log());
}

std::optional<ltest::wmm::ExecutionGraph::FutexLocation>
ltest::wmm::ExecutionGraph::FindFutexLocation(void* addr) const {
  const auto key = reinterpret_cast<uintptr_t>(addr);
  auto it = locationByAddr.upper_bound(key);
  if (it == locationByAddr.begin()) return std::nullopt;
  --it;
  const size_t offset = key - it->first;
  const auto& location = it->second;
  if (location.size == sizeof(int32_t) && offset == 0) {
    return FutexLocation{location, offset};
  }
  // A futex can address either 32-bit half of a single 64-bit atomic.
  if (location.size == sizeof(int64_t) &&
      (offset == 0 || offset == sizeof(uint32_t))) {
    return FutexLocation{location, offset};
  }
  return std::nullopt;
}

std::optional<uint32_t> ltest::wmm::ExecutionGraph::ReadFutexWord(void* addr,
                                                                int threadId) {
  const auto word = FindFutexLocation(addr);
  if (!word) return std::nullopt;
  const auto& [atomic, offset] = *word;
  auto& visibility = futexVisibility[{atomic.id, offset}];
  if (atomic.size == sizeof(int32_t)) {
    return static_cast<uint32_t>(graph.AddReadEvent<int32_t>(
        atomic.id, threadId, MemoryOrder::Relaxed, &visibility));
  }
  const auto value = graph.AddReadEvent<int64_t>(
      atomic.id, threadId, MemoryOrder::Relaxed, &visibility);
  uint32_t result;
  std::memcpy(&result, reinterpret_cast<const char*>(&value) + offset,
              sizeof(result));
  return result;
}

void ltest::wmm::ExecutionGraph::PublishFutexWord(void* addr, int threadId) {
  if (const auto word = FindFutexLocation(addr)) {
    // A later comparison must account for prior writes even if the wake
    // finds an empty queue. The clock constrains reads of this word only.
    futexVisibility[{word->atomic.id, word->offset}].UniteWith(
        graph.ThreadClock(threadId));
  }
}

extern "C" void __ltest_begin_storage_lifetime(void* addr, uint64_t size) {
  if (CanTrackStorage() && size != 0) {
    ltest::SchedCtxGuard guard;
    ltest::wmm::ExecutionGraph::GetInstance().ForgetStorage(
        reinterpret_cast<uintptr_t>(addr), size);
  }
}

extern "C" void __ltest_heap_allocation(void* addr, uint64_t size,
                                       void* previous) {
  if (CanTrackStorage() && addr) {
    ltest::SchedCtxGuard guard;
    ltest::wmm::ExecutionGraph::GetInstance().AllocateStorage(addr, size,
                                                             previous);
  }
}

extern "C" void __ltest_heap_free(void* addr) {
  if (CanTrackStorage() && addr) {
    ltest::SchedCtxGuard guard;
    ltest::wmm::ExecutionGraph::GetInstance().FreeStorage(addr);
  }
}

// The generated hooks carry value bits as uint64_t. The suffix determines the
// type used for the atomic operation, and the caller truncates the result.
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
