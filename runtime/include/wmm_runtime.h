#pragma once

#include <cstdint>

namespace ltest::wmm {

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

uint64_t __ltest_wmm_load_i1(void* addr, int order);
uint64_t __ltest_wmm_load_i8(void* addr, int order);
uint64_t __ltest_wmm_load_i16(void* addr, int order);
uint64_t __ltest_wmm_load_i32(void* addr, int order);
uint64_t __ltest_wmm_load_i64(void* addr, int order);

// candidate's load api for llvmpass
int __ltest_wmm_load_candidates_i1(void* addr, int order);
int __ltest_wmm_load_candidates_i8(void* addr, int order);
int __ltest_wmm_load_candidates_i16(void* addr, int order);
int __ltest_wmm_load_candidates_i32(void* addr, int order);
int __ltest_wmm_load_candidates_i64(void* addr, int order);

bool __ltest_wmm_load_apply_i1(int choice_index);
int8_t __ltest_wmm_load_apply_i8(int choice_index);
int16_t __ltest_wmm_load_apply_i16(int choice_index);
int32_t __ltest_wmm_load_apply_i32(int choice_index);
int64_t __ltest_wmm_load_apply_i64(int choice_index);


void __ltest_wmm_store_i1(void* addr, int order, uint64_t value);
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

uint64_t __ltest_wmm_cmpxchg_i1(void* addr, void* expected, uint64_t desired,
                              int success_order, int failure_order,
                              uint64_t is_weak);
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
