#pragma once
#include <algorithm>
#include <cstdint>
#include <random>
#include <utility>
#include <vector>

#include "lib.h"
#include "pick_strategy.h"

namespace ltest {

// Allows a random thread to work.
// Randoms new task.
template <typename TargetObj, StrategyTaskVerifier Verifier>
struct RandomStrategy : PickStrategy<TargetObj, Verifier> {
 private:
  MappedStrategyState<BaseStrategySharedState> shared_state;

 public:
  using Base = PickStrategy<TargetObj, Verifier>;
  using TargetFactory = typename Base::TargetFactory;

  explicit RandomStrategy(size_t threads_count,
                          std::vector<TaskBuilder> constructors,
                          std::vector<int> weights,
                          TargetFactory target_factory)
      : Base{threads_count, std::move(constructors), std::move(target_factory)},
        weights{std::move(weights)} {
    // An empty vector means all threads, including future ones, have weight 1.
    if (std::ranges::all_of(this->weights, [](int w) { return w == 1; }))
      this->weights.clear();
  }

  BaseStrategySharedState &GetSharedState() override { return *shared_state; }

  std::optional<size_t> Pick() override {
    if (pending_pick) return std::exchange(pending_pick, std::nullopt);
    if (!weights.empty()) weights.resize(this->threads.size(), 1);
    this->template CollectRunnableThreads<false>(weights);
    return PickWeightedThread();
  }

  bool SupportsInlineContinuation() const override { return Base::kExternal; }

  bool TryContinueCurrent(CoroBase& task, size_t thread_id) override {
    if (!this->CanPickOnFiber(task, thread_id) ||
        !this->template CollectRunnableThreads<true>(weights))
      return false;
    auto next = PickWeightedThread();
    if (next == thread_id) return true;
    // The scheduler must use this draw when switching to another thread.
    pending_pick = next;
    return false;
  }

  std::optional<size_t> PickSchedule() override {
    if (!weights.empty()) weights.resize(this->threads.size(), 1);
    this->CollectScheduledThreads(weights);
    return PickWeightedThread();
  }

 private:
  using Base::pending_pick;
  using Base::runnable_threads;
  std::vector<int> weights;

  std::optional<size_t> PickWeightedThread() {
    if (runnable_threads.empty()) return std::nullopt;
    if (runnable_threads.size() == 1) return runnable_threads.front();

    if (weights.empty()) {
      auto index = std::uniform_int_distribution<size_t>(
          0, runnable_threads.size() - 1)(this->GetSharedState().rng);
      return runnable_threads[index];
    }

    std::uint64_t total = 0;
    for (size_t thread : runnable_threads) total += weights[thread];
    auto ticket = std::uniform_int_distribution<std::uint64_t>(0, total - 1)(
        this->GetSharedState().rng);
    for (size_t thread : runnable_threads) {
      const auto weight = static_cast<std::uint64_t>(weights[thread]);
      if (ticket < weight) return thread;
      ticket -= weight;
    }
    return std::nullopt;
  }
};

}  // namespace ltest
