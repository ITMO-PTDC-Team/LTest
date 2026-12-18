#pragma once

#include <cassert>
#include <limits>
#include <optional>
#include <random>
#include <utility>

#include "pick_strategy.h"

namespace ltest {

struct PctSharedState : StrategySharedState<PctSharedState> {
  size_t completed_rounds = 0;
  long double total_length = 0;
};

// https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/asplos277-pct.pdf
// K represents the maximal number of potential switches in the program
// Although it's impossible to predict the exact number of switches(since it's
// equivalent to the halt problem), k should be good approximation
template <typename TargetObj, StrategyTaskVerifier Verifier>
struct PctStrategy : public PickStrategy<TargetObj, Verifier> {
 private:
  MappedStrategyState<PctSharedState> shared_state;

 public:
  using Base = PickStrategy<TargetObj, Verifier>;
  using TargetFactory = typename Base::TargetFactory;

  PctStrategy(size_t threads_count, std::vector<TaskBuilder> ctrs,
              TargetFactory target_factory)
      : Base(threads_count, std::move(ctrs), std::move(target_factory)) {}

  PctSharedState& GetSharedState() override { return *shared_state; }

  void StartNextRound(const CustomRound* custom_round = nullptr) override {
    current_depth = this->GetSharedState().completed_rounds % 50 + 1;
    current_schedule_length = 0;
    Base::StartNextRound(custom_round);
    if (!custom_round ||
        attempt_session->request.kind != AttemptKind::Generate) {
      PrepareForDepth(current_depth, MeanLength());
    }
    if (attempt_session->request.kind == AttemptKind::Generate)
      ++this->GetSharedState().completed_rounds;
  }

  size_t HighestPriorityThread() const {
    size_t best = runnable_threads.front();
    for (size_t i : runnable_threads) {
      if (priorities[best] <= priorities[i]) best = i;
    }
    return best;
  }

  bool AvoidLivelock(size_t& index, bool can_reshuffle) {
    const bool overdue = std::any_of(
        runnable_threads.begin(), runnable_threads.end(), [&](size_t i) {
          return i != index && missed_selections[i] >= kOverdueAfter;
        });
    auto& rng = this->GetSharedState().rng;
    const bool reshuffle =
        pending_reshuffle ||
        (overdue && std::bernoulli_distribution(kReshuffleProbability)(rng));
    if (reshuffle) {
      if (!can_reshuffle) {
        // The scheduler applies the reshuffle using this draw.
        pending_reshuffle = true;
        return false;
      }
      pending_reshuffle = false;
      // Shuffle runnable priorities in place; the resulting order persists.
      // These extra changes do not inherit PCT's original probability bound.
      for (size_t remaining = runnable_threads.size(); remaining > 1;
           --remaining) {
        const size_t other =
            std::uniform_int_distribution<size_t>(0, remaining - 1)(rng);
        std::swap(priorities[runnable_threads[remaining - 1]],
                  priorities[runnable_threads[other]]);
      }
      index = HighestPriorityThread();
    }

    // Blocked time does not count. Only a selection clears a thread's wait.
    for (const size_t i : runnable_threads) {
      missed_selections[i] =
          i == index ? 0 : std::min(missed_selections[i] + 1, kOverdueAfter);
    }
    return true;
  }

  std::optional<size_t> PickThread(std::optional<size_t> current) {
    const bool on_fiber = current.has_value();
    if (runnable_threads.empty()) return std::nullopt;
    size_t index_of_max =
        pending_pick ? *pending_pick : HighestPriorityThread();
    pending_pick.reset();
    if ((on_fiber && index_of_max != *current) ||
        !AvoidLivelock(index_of_max, !on_fiber)) {
      // The scheduler finishes this choice using the same runnable set.
      pending_pick = index_of_max;
      return std::nullopt;
    }

    // Check whether the priority change is required
    current_schedule_length++;
    if (attempt_session->request.kind == AttemptKind::Generate)
      ++this->GetSharedState().total_length;
    for (size_t i = 0; i < priority_change_points.size(); ++i) {
      if (current_schedule_length == priority_change_points[i]) {
        priorities[index_of_max] = current_depth - i - 1;
      }
    }

    return index_of_max;
  }

  std::optional<size_t> Pick() override {
    while (priorities.size() < this->threads.size()) AddPriority();
    if (!pending_pick) this->template CollectRunnableThreads<false>();
    return PickThread(std::nullopt);
  }

  bool SupportsInlineContinuation() const override { return Base::kExternal; }

  bool TryContinueCurrent(CoroBase& task, size_t thread_id) override {
    return this->CanPickOnFiber(task, thread_id) &&
           priorities.size() == this->threads.size() &&
           this->template CollectRunnableThreads<true>() &&
           PickThread(thread_id).has_value();
  }

  std::optional<size_t> PickSchedule() override {
    while (priorities.size() < this->threads.size()) AddPriority();
    this->CollectScheduledThreads();
    return PickThread(std::nullopt);
  }

  void SetCustomRound(const CustomRound& custom_round) override {
    Base::SetCustomRound(custom_round);
    PrepareForDepth(current_depth, MeanLength());
  }

 private:
  size_t MeanLength() {
    const auto& state = this->GetSharedState();
    return state.completed_rounds
               ? std::max<size_t>(1,
                                  state.total_length / state.completed_rounds)
               : 1;
  }

  void PrepareForDepth(size_t depth, size_t k) {
    pending_reshuffle = false;
    missed_selections.clear();
    // Because we have custom rounds, take the
    // threads count from the vector size and not
    // from the threads_count field, which shows the passed threads count
    // argument from the command string
    size_t threads_count = this->threads.size();

    priorities.clear();
    priorities.reserve(threads_count);
    while (priorities.size() < threads_count) {
      AddPriority();
    }

    // Generates priority_change_points
    auto k_distribution =
        std::uniform_int_distribution<std::mt19937::result_type>(1, k);
    priority_change_points = std::vector<size_t>(depth - 1);
    for (size_t i = 0; i < depth - 1; ++i) {
      priority_change_points[i] = k_distribution(this->GetSharedState().rng);
    }
  }

  void UpdateSimulatorState(size_t thread_id) override {
    Base::UpdateSimulatorState(thread_id);
    if (this->threads.size() > this->priorities.size()) {
      AddPriority();
    }
  }

  void AddPriority() {
    const size_t min_priority = current_depth;
    auto priority_distribution = std::uniform_int_distribution(
        min_priority, std::numeric_limits<size_t>::max());

    size_t priority;
    do {
      priority = priority_distribution(this->GetSharedState().rng);
    } while (std::find(priorities.begin(), priorities.end(), priority) !=
             priorities.end());
    priorities.push_back(priority);
    missed_selections.push_back(0);
  }

  size_t current_depth = 1;
  size_t current_schedule_length = 0;
  static constexpr size_t kOverdueAfter = 1000;
  static constexpr double kReshuffleProbability = 0.01;
  std::vector<size_t> missed_selections;
  using Base::pending_pick;
  using Base::runnable_threads;
  bool pending_reshuffle = false;
  std::vector<size_t> priorities;
  std::vector<size_t> priority_change_points;
};

}  // namespace ltest
