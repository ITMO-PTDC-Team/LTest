#include "include/attempt.h"

namespace ltest {
bool IsTargetFailure(int result) {
  return result == AssertionFailure || result == NonLinearizable ||
         result == Deadlock;
}

bool MeaningfulFailure(const AttemptReport& report) {
  if (!IsTargetFailure(report.result)) return false;

  std::unordered_set<int> started, finished;
  for (auto& e : report.events) {
    if (e.IsStart())
      started.insert(e.operation);
    else if (e.IsFinish())
      finished.insert(e.operation);
  }

  if (started.empty()) return false;
  if (report.result != Deadlock) return true;
  for (int id : started)
    if (!finished.contains(id)) return true;
  return false;
}

void RemoveOperations(AttemptRequest& request,
                      const std::unordered_set<int>& removed) {
  std::erase_if(request.operations,
                [&](const auto& op) { return removed.contains(op.id); });
  std::erase_if(request.ordering, [&](const auto& action) {
    if (const auto* id = std::get_if<int>(&action))
      return removed.contains(*id);
    return removed.contains(std::get<ExpireWait>(action).operation);
  });
}

AttemptSession* attempt_session = nullptr;

}  // namespace ltest
