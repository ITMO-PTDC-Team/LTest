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

Strategy* GetActiveStrategy() {
  return g_active_strategy;
}

void Strategy::ResetWmmGraph(int threads_count) {
  if (ltest::wmm::wmm_enabled) {
    g_active_strategy = this;
    wmm_graph.Reset(threads_count);
  }
}

}  // namespace ltest
