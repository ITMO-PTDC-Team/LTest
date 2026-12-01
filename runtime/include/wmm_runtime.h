#pragma once

#include <cstdint>

namespace ltest::wmm {

// Plain loads and stores share the width-specific hook ABI with atomics.
inline constexpr int kPlainAccess = -1;

/// Operation codes shared by the LLVM pass and WMM runtime.
enum class AtomicRmwOp : int {
  FetchAdd = 0,
  FetchSub = 1,
  FetchAnd = 2,
  FetchOr = 3,
  FetchXor = 4,
  Exchange = 5,
  FetchMax = 6,
  FetchMin = 7,
  FetchUMax = 8,
  FetchUMin = 9,
};

}  // namespace ltest::wmm

#ifdef __cplusplus
extern "C" {
#endif

// strategy's choice for read candidates
// index in [0, candidates_count)
int __ltest_wmm_choice(int candidates_count);

void __ltest_begin_storage_lifetime(void* addr, uint64_t size);
void __ltest_heap_allocation(void* addr, uint64_t size, void* previous);
void __ltest_heap_free(void* addr);

uint64_t __ltest_wmm_load_i8(void* addr, int order);
uint64_t __ltest_wmm_load_i16(void* addr, int order);
uint64_t __ltest_wmm_load_i32(void* addr, int order);
uint64_t __ltest_wmm_load_i64(void* addr, int order);

void __ltest_wmm_store_i8(void* addr, int order, uint64_t value);
void __ltest_wmm_store_i16(void* addr, int order, uint64_t value);
void __ltest_wmm_store_i32(void* addr, int order, uint64_t value);
void __ltest_wmm_store_i64(void* addr, int order, uint64_t value);

uint64_t __ltest_wmm_rmw_i8(void* addr, int order, ltest::wmm::AtomicRmwOp op,
                           uint64_t operand);
uint64_t __ltest_wmm_rmw_i16(void* addr, int order, ltest::wmm::AtomicRmwOp op,
                            uint64_t operand);
uint64_t __ltest_wmm_rmw_i32(void* addr, int order, ltest::wmm::AtomicRmwOp op,
                            uint64_t operand);
uint64_t __ltest_wmm_rmw_i64(void* addr, int order, ltest::wmm::AtomicRmwOp op,
                            uint64_t operand);

uint64_t __ltest_wmm_cmpxchg_i8(void* addr, void* expected, uint64_t desired,
                              int success_order, int failure_order,
                              uint64_t is_weak);
uint64_t __ltest_wmm_cmpxchg_i16(void* addr, void* expected, uint64_t desired,
                               int success_order, int failure_order,
                               uint64_t is_weak);
uint64_t __ltest_wmm_cmpxchg_i32(void* addr, void* expected, uint64_t desired,
                               int success_order, int failure_order,
                               uint64_t is_weak);
uint64_t __ltest_wmm_cmpxchg_i64(void* addr, void* expected, uint64_t desired,
                               int success_order, int failure_order,
                               uint64_t is_weak);

#ifdef __cplusplus
}
#endif
