#pragma once
#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <unordered_set>
#include <variant>

#include "lib.h"
#include "pretty_print.h"
#include "scheduler_fwd.h"
#include "stable_vector.h"

namespace ltest {

struct CreatedThreadInfo {
  std::function<void*(void*)> function;
  std::string name;
};

struct JoinThreadInfo {
  enum class Mode { Wait, Try, Timed, Poll };
  uint64_t thread_id;
  void** retval;
  Mode mode;
  int* result;
};

extern uint64_t current_max_thread_id;
extern std::optional<std::variant<CreatedThreadInfo, JoinThreadInfo>> thread_info;

inline std::string GetThreadResultToString(const ValueWrapper&) {
  return "Thread result";
}

class OSSimulator {
  std::unordered_map<uint64_t, JoinThreadInfo> join_pairs;
  std::unordered_set<uint64_t> joined_threads;

  void CompleteJoin(size_t thread, const JoinThreadInfo& info);

 public:
  virtual ~OSSimulator() = default;
  bool CanThreadContinue(std::size_t number);
  bool UpdateOSState(size_t thread);

 protected:
  bool HasPendingJoins() const { return !join_pairs.empty(); }
  bool IsJoining(size_t thread_id) const {
    return join_pairs.contains(thread_id);
  }
  std::vector<StableVector<Task>> threads;
};

}  // namespace ltest
