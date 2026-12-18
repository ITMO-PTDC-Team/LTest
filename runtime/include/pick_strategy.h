
#pragma once
#include <algorithm>
#include <memory>
#include <numeric>
#include <random>
#include <ranges>
#include <span>

#include "scheduler.h"

namespace ltest {

template <typename TargetObj, StrategyTaskVerifier Verifier>
struct PickStrategy : public BaseStrategyWithThreads<TargetObj, Verifier> {
  virtual std::optional<size_t> Pick() = 0;

  virtual std::optional<size_t> PickSchedule() = 0;

  using Base = BaseStrategyWithThreads<TargetObj, Verifier>;
  using TargetFactory = typename Base::TargetFactory;

  explicit PickStrategy(size_t threads_count,
                        std::vector<TaskBuilder> constructors,
                        TargetFactory target_factory)
      : Base(threads_count, std::move(constructors),
             std::move(target_factory)) {}

  void StartNextRound(const CustomRound* custom_round = nullptr) override {
    Base::StartNextRound(custom_round);
    pending_pick.reset();
    if constexpr (kExternal) {
      live_threads.resize(this->threads.size());
      std::iota(live_threads.begin(), live_threads.end(), size_t{0});
    }
  }

  std::optional<size_t> NextThreadId() override { return Pick(); }

  StrategyNextResult NextSchedule() override {
    if (auto action = this->GetReplayAction()) return *action;
    auto& round_schedule = this->round_schedule;
    auto current_thread_opt = PickSchedule();
    if (!current_thread_opt.has_value()) {
      return DEADLOCK;
    }
    size_t current_thread = current_thread_opt.value();
    int next_task_index = this->GetNextTaskInThread(current_thread);
    round_schedule[current_thread] = next_task_index;
    return TaskWithMetaData{this->threads[current_thread][next_task_index],
                            current_thread};
  }

 protected:
  static constexpr bool kExternal =
      std::is_same_v<Verifier, OnlyOneTaskPerThreadVerifier>;

  void UpdateSimulatorState(size_t thread_id) override {
    const auto count = this->threads.size();
    Base::UpdateSimulatorState(thread_id);
    if constexpr (kExternal) {
      if (this->threads.size() > count) live_threads.push_back(count);
      // Only external threads retire permanently. Preserve selection order.
      if (this->threads[thread_id].back()->IsReturned())
        std::erase(live_threads, thread_id);
    }
  }

  auto LiveThreads() const {
    if constexpr (kExternal)
      return std::span<const size_t>(live_threads);
    else
      return std::views::iota(size_t{0}, this->threads.size());
  }

  CoroBase* LastTask(size_t thread_id) const {
    const auto& queue = this->threads[thread_id];
    if (queue.empty()) return nullptr;
    return (kExternal ? queue.front() : queue.back()).get();
  }

  bool CanPickOnFiber(CoroBase& task, size_t thread_id) const {
    // The full scheduler handles simulator updates and readiness callbacks.
    if (task.IsReturned() || HasTestFailure() || thread_info ||
        HasIoWaiters() || !block_manager.timed_waiters.empty() ||
        thread_id >= this->threads.size())
      return false;

    return LastTask(thread_id) == &task;
  }

  template <bool on_fiber>
  bool CollectRunnableThreads(std::span<const int> weights = {}) {
    runnable_threads.clear();
    // A pick on the fiber must never allocate.
    if constexpr (!on_fiber && kExternal)
      runnable_threads.reserve(live_threads.capacity());
    const bool check_joins = !kExternal || this->HasPendingJoins();
    const bool check_io = !on_fiber && HasIoWaiters();
    const bool allow_new_tasks = this->AllowNewTasks();
    for (size_t i : LiveThreads()) {
      if (!weights.empty() && weights[i] == 0) continue;
      auto* task = LastTask(i);
      if (!allow_new_tasks && (!task || task->IsReturned())) continue;
      if (on_fiber && task && task->hasWakeupCondition()) return false;
      if (task && task->IsBlocked(check_io)) {
        if (!on_fiber) {
          debug(stderr, "blocked on %p val %ld\n",
                reinterpret_cast<void*>(task->GetBlockState().addr),
                task->GetBlockState().value);
        }
        continue;
      }
      // Only the scheduler can complete a join after a return or timeout.
      if (check_joins &&
          (on_fiber ? this->IsJoining(i) : !this->CanThreadContinue(i)))
        continue;
      runnable_threads.push_back(i);
    }
    return !runnable_threads.empty();
  }

  void CollectScheduledThreads(std::span<const int> weights = {}) {
    runnable_threads.clear();
    auto& threads = this->threads;
    for (size_t i = 0; i < threads.size(); ++i) {
      if (!weights.empty() && weights[i] == 0) continue;
      int task_index = this->GetNextTaskInThread(i);
      if (task_index == threads[i].size() || !this->CanThreadContinue(i) ||
          threads[i][task_index]->IsBlocked())
        continue;
      runnable_threads.push_back(i);
    }
  }

  std::vector<size_t> live_threads;
  std::vector<size_t> runnable_threads;
  std::optional<size_t> pending_pick;
};

}  // namespace ltest
