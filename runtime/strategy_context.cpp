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
  return g_active_strategy ? g_active_strategy->ChooseReadCandidate(candidates)
                           : 0;
}

void Strategy::ResetWmmGraph(int threads_count) {
  if (ltest::wmm::wmm_enabled) {
    g_active_strategy = this;
    wmm_graph.Reset(threads_count);
  }
}

}  // namespace ltest
