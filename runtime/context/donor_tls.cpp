#include "donor_tls.h"

#include <libsyscall_intercept_hook_point.h>
#include <linux/futex.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>

#include <algorithm>
#include <boost/context/protected_fixedsize_stack.hpp>
#include <boost/context/stack_traits.hpp>
#include <cassert>
#include <cerrno>
#include <limits>
#include <new>
#include <stdexcept>
#include <system_error>

#include "../include/blocking_primitives.h"
#include "../include/coro_ctx_guard.h"
#include "../include/fiber_stack.h"
#include "../include/thread_tls.h"

namespace ltest {

void DonorTls::SetState(State next) {
  state_.store(next, std::memory_order_release);
  syscall_no_intercept(SYS_futex, &state_, FUTEX_WAKE_PRIVATE, 1, nullptr,
                       nullptr, 0);
}

// No libc or TLS access: the executor may be borrowing the donor's TLS.
void DonorTls::WaitWhile(State expected) {
  while (state_.load(std::memory_order_acquire) == expected) {
    syscall_no_intercept(SYS_futex, &state_, FUTEX_WAIT_PRIVATE, expected,
                         nullptr, nullptr, 0);
  }
}

thread_local DonorTls* DonorTls::zombie_ = nullptr;

void* DonorTls::Start(void* argument) {
  auto& donor = *static_cast<DonorTls*>(argument);
  donor.pointer_ = CurrentTlsBase();
  donor.debug_.donor_tid = syscall_no_intercept(SYS_gettid);
  donor.SetState(Parked);
  donor.WaitWhile(Parked);
  zombie_ = &donor;
  ltest_coro_ctx = true;
  // libc runs the registered C++ and pthread-key destructors on this thread.
  return nullptr;
}

DonorTls::DonorTls(std::size_t logical_id) {
  SchedCtxGuard scheduler;
  debug_.logical_id = logical_id;
  if (!debug_executor_tid)
    debug_executor_tid = syscall_no_intercept(SYS_gettid);

  auto check = [](int error, const char* operation) {
    if (error)
      throw std::system_error(error, std::generic_category(), operation);
  };
  pthread_attr_t attributes;
  check(pthread_attr_init(&attributes), "initializing TLS donor attributes");
  boost::context::stack_context mapping;
  try {
    std::size_t native_size;
    check(pthread_attr_getstacksize(&attributes, &native_size),
          "reading TLS donor stack size");
    const auto page = boost::context::stack_traits::page_size();
    native_size = detail::FiberStackMappingSize(native_size) - page;
    stack_.size = detail::FiberStackMappingSize(GetFiberStackSize());
    const auto maximum = std::numeric_limits<std::size_t>::max();
    if (stack_.size > maximum - page ||
        native_size > maximum - stack_.size - page)
      throw std::bad_alloc();
    mapping = boost::context::protected_fixedsize_stack(stack_.size + native_size)
                  .allocate();
    native_mapping_size_ = native_size + page;
    stack_.sp = static_cast<char*>(mapping.sp) - native_mapping_size_;
    // Separate downward-growing stacks: target execution below, native
    // parking and TLS cleanup above. pthread_attr_setstack supplies no guard.
    if (mprotect(stack_.sp, page, PROT_NONE))
      throw std::system_error(errno, std::generic_category(),
                              "guarding TLS donor stacks");
    check(pthread_attr_setstack(
              &attributes, static_cast<char*>(stack_.sp) + page, native_size),
          "setting TLS donor stack");
    check(pthread_create(&handle_, &attributes, Start, this),
          "creating TLS donor pthread");
  } catch (...) {
    pthread_attr_destroy(&attributes);
    if (mapping.sp)
      boost::context::protected_fixedsize_stack().deallocate(mapping);
    throw;
  }
  pthread_attr_destroy(&attributes);
}

void DonorTls::FinishStartup() {
  WaitWhile(Starting);
  debug_.next = debug_threads;
  debug_threads = &debug_;
  debug_registered_ = true;
}

boost::context::stack_context DonorTls::AcquireStack(std::size_t bytes) {
  if (stack_in_use_ || stack_.size != detail::FiberStackMappingSize(bytes))
    return {};
  stack_in_use_ = true;
  return stack_;
}

bool DonorTls::ReleaseStack(
    const boost::context::stack_context& stack) noexcept {
  if (stack.sp != stack_.sp) return false;
  assert(stack_in_use_ && stack.size == stack_.size);
  stack_in_use_ = false;
  return true;
}

void* DonorTls::ThreadPointer() const {
  if (!pointer_) throw std::runtime_error("cannot resume an exited TLS thread");
  return pointer_;
}

void DonorTls::RequestCleanup() {
  assert(CurrentTlsBase() == pointer_);
  // Request only; the donor stays parked until the executor gives back TLS.
  cleanup_requested_ = true;
}

void DonorTls::TrackRobustMutex(robust_mutex& mutex) {
  held_robust_mutexes_.push_back(&mutex);
}

void DonorTls::UntrackRobustMutex(robust_mutex& mutex) {
  const auto it = std::find(held_robust_mutexes_.begin(),
                            held_robust_mutexes_.end(), &mutex);
  assert(it != held_robust_mutexes_.end());
  held_robust_mutexes_.erase(it);
}

bool DonorTls::ResumeCleanup() {
  if (!cleanup_requested_) return true;
  assert(pointer_ && CurrentTlsBase() != pointer_);
  SetState(Running);
  while (state_.load(std::memory_order_acquire) == Running) {
    // Let native exit wake the join immediately. Bound the wait because a
    // destructor can yield and need another scheduler resume before exiting.
    timespec deadline;
    if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0)
      throw std::system_error(errno, std::generic_category(),
                              "reading the TLS cleanup clock");
    deadline.tv_nsec += 10000;
    if (deadline.tv_nsec >= 1000000000) {
      ++deadline.tv_sec;
      deadline.tv_nsec -= 1000000000;
    }
    const int error =
        pthread_clockjoin_np(handle_, nullptr, CLOCK_MONOTONIC, &deadline);
    if (!error) {
      pointer_ = nullptr;
      debug_.donor_tid = 0;
      // The native guard starts immediately above the fiber stack.
      if (munmap(stack_.sp, native_mapping_size_) != 0)
        throw std::system_error(errno, std::generic_category(),
                                "unmapping TLS donor stack");
      // TLS destructors have finished. Mark locks the logical thread still
      // owns before the scheduler reports the thread as returned.
      for (auto* mutex : held_robust_mutexes_) mutex->OnOwnerExit();
      held_robust_mutexes_.clear();
      return true;
    }
    if (error != ETIMEDOUT)
      throw std::system_error(error, std::generic_category(),
                              "joining TLS donor pthread");
  }
  return false;
}

bool DonorTls::YieldCleanup() {
  if (!zombie_) return false;
  SchedCtxGuard guard;
  zombie_->SetState(Yielded);
  zombie_->WaitWhile(Yielded);
  return true;
}

}  // namespace ltest
