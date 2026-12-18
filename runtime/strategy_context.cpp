#include "include/scheduler.h"

namespace ltest {
namespace {
Strategy* g_active_strategy = nullptr;
}

Strategy::~Strategy() {
  if (g_active_strategy == this) {
    g_active_strategy = nullptr;
  }
}

size_t wmm::ChooseReadCandidate(std::span<wmm::Event* const> candidates) {
  if (!wmm_enabled || !g_active_strategy) return 0;
  return g_active_strategy->ChooseReadCandidate(candidates);
}

bool TryContinueCurrentTask(CoroBase& task, size_t thread_id) {
  return g_active_strategy &&
         g_active_strategy->TryContinueCurrent(task, thread_id);
}

void Strategy::ResetRoundContext(int threads_count) {
  g_active_strategy = this;
  if (wmm::wmm_enabled) wmm_graph.Reset(threads_count);
}

}  // namespace ltest
