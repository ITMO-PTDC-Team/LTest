#include "include/lib.h"

#include <atomic>
#include <cassert>
#include <cstdint>
#include <string>
#include <utility>
#include <vector>

#include "context/donor_tls.h"
#include "coro_ctx_guard.h"
#include "logger.h"
#include "scheduler.h"
#include "thread_tls.h"
#include "value_wrapper.h"

namespace ltest {

// See comments in the lib.h.
Task this_coro{};
int this_thread_id = -1;
size_t logical_thread_count = 0;

boost::context::fiber sched_ctx;
bool ltest_initialized = false;

namespace {
size_t fiber_stack_size = boost::context::stack_traits::default_size();
std::atomic<std::uint64_t> g_dual_event_seqno{0};
bool inline_continuation_enabled = false;
}  // namespace

void SetFiberStackSize(size_t bytes) { fiber_stack_size = bytes; }

std::size_t GetFiberStackSize() { return fiber_stack_size; }

FiberStackAllocator MakeFiberStack(std::size_t thread) {
  return {GetLogicalThreadTls(thread), fiber_stack_size};
}

std::vector<TaskBuilder> task_builders{};

// Test failure tracking for litmus tests, which could expectedly fail.
namespace {
bool test_failed{false};
std::string test_failure_message{};
}  // namespace

void SetTestFailure(std::string message) {
  test_failure_message = std::move(message);
  test_failed = true;
}

bool HasTestFailure() { return test_failed; }

const std::string& GetTestFailureMessage() { return test_failure_message; }

void ClearTestFailure() {
  test_failed = false;
  test_failure_message.clear();
}

Task CoroBase::GetPtr() { return shared_from_this(); }

void CoroBase::EmitDualEvent(DualEventKind kind, ValueWrapper result) {
  SchedCtxGuard guard;
  pending_dual_events_.push_back(
      DualEvent{kind, g_dual_event_seqno.fetch_add(1, std::memory_order_relaxed),
                std::move(result)});
}

std::vector<CoroBase::DualEvent> CoroBase::DrainDualEvents() {
  std::vector<DualEvent> out;
  out.swap(pending_dual_events_);
  return out;
}

void CoroBase::Resume(size_t resumed_thread_id,
                      bool allow_inline_continuation) {
  SchedCtxGuard guard;
  this_coro = this->GetPtr();
  this_thread_id = resumed_thread_id;
  assert(!returned);
  auto& tls = GetLogicalThreadTls(resumed_thread_id);
  if (ctx || !tls.CleanupRequested()) {
    DebugFiberScope deb(tls.DebugInfo(), ctx, name);
    void* pointer = tls.ThreadPointer();
    inline_continuation_enabled = allow_inline_continuation;
    if (ctx) {
      ctx.set_tls_base(pointer);
      ctx = std::move(ctx).resume();
    } else {
      StartContext(resumed_thread_id, pointer);
    }
    inline_continuation_enabled = false;
    // pthread_exit leaves a suspended stack. Keep it until _exit without
    // unwinding it after its TLS is retired.
    if (returned && ctx) (void)new boost::context::fiber(std::move(ctx));
  }
  if (!ctx) {
    returned = tls.ResumeCleanup();
  }
  this_coro.reset();
  this_thread_id = -1;
}

void CoroBase::setWakeupCondition(std::function<bool()> cond) {
  SchedCtxGuard guard;
  wakeup_condition_ = std::move(cond);
}

void CoroBase::clearWakeupCondition() {
  SchedCtxGuard guard;
  wakeup_condition_ = nullptr;
}

bool CoroBase::checkWakeupCondition() const {
  return wakeup_condition_ ? wakeup_condition_() : false;
}

int CoroBase::GetId() const { return id; }

ValueWrapper CoroBase::GetRetVal() const {
  assert(IsReturned());
  return ret;
}

CoroBase::~CoroBase() {
  // Suspended coroutines are abandoned when the worker exits; never unwind
  // them to clean up an attempt. Only completed tasks may be destroyed.
  assert(IsReturned() && "Task not returned at destruction");
  block_manager.CancelWait(wait_);
}

std::string_view CoroBase::GetName() const { return name; }

}  // namespace ltest

static void Yield(bool allow_inline_continuation) {
  if (!ltest::ltest_coro_ctx || ltest::ltest_target_construction) [[unlikely]] {
    return;
  }
  if (ltest::DonorTls::YieldCleanup()) return;
  assert(ltest::this_coro && ltest::sched_ctx);
  if (allow_inline_continuation && ltest::inline_continuation_enabled &&
      ltest::TryContinueCurrentTask(*ltest::this_coro, ltest::this_thread_id))
    return;
  ltest::ltest_coro_ctx = false;
  ltest::sched_ctx = std::move(ltest::sched_ctx).resume();
  ltest::ltest_coro_ctx = true;
}

extern "C" void CoroYield() { Yield(false); }

void ltest::CoroYieldOrContinue() { Yield(true); }

extern "C" void CoroutineStatusChange(char*, bool) { CoroYield(); }

extern "C" void CoroYieldIfConcurrent() {
  if (ltest::logical_thread_count != 1) Yield(true);
}

namespace ltest {

void CoroBase::Terminate() {
  returned = true;
  block_manager.CancelWait(wait_);
  wait_.state = {};
  clearWakeupCondition();
}

void CoroBase::TerminateWith(const ValueWrapper& value) {
  Terminate();
  ret = value;
}

}  // namespace ltest
