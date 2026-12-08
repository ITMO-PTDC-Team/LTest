#include "os_simulator.h"

#include <pthread.h>

#include <cerrno>

#include "thread_tls.h"
#include "wmm/wmm.h"

namespace ltest {

std::optional<std::variant<CreatedThreadInfo, JoinThreadInfo>> thread_info;
uint64_t current_max_thread_id = 0;

template <class... Ts>
struct Overloads : Ts... {
  using Ts::operator()...;
};

std::vector<std::string> PrintThreadArgs(const std::shared_ptr<void>&) {
  return {""};
}

void OSSimulator::CompleteJoin(size_t thread, const JoinThreadInfo& info) {
  const auto& task = threads[info.thread_id].back();
  if (wmm::wmm_enabled) {
    wmm::ExecutionGraph::GetInstance().OnThreadJoined(thread, info.thread_id);
  }
  if (info.retval != nullptr) {
    *info.retval = task->GetRetVal().GetValue<void*>();
  }
  joined_threads.insert(info.thread_id);
  *info.result = 0;
}

bool OSSimulator::CanThreadContinue(std::size_t thread) {
  auto it = join_pairs.find(thread);
  if (it == join_pairs.end()) return true;
  const auto& info = it->second;
  if (info.mode == JoinThreadInfo::Mode::Timed &&
      threads[thread].back()->WasTimedOut()) {
    *info.result = ETIMEDOUT;
  } else if (threads[info.thread_id].back()->IsReturned()) {
    CompleteJoin(thread, info);
  } else {
    return false;
  }
  join_pairs.erase(it);
  return true;
}

bool OSSimulator::UpdateOSState(size_t thread) {
  if (!join_pairs.empty() && threads[thread].back()->IsReturned()) {
    block_manager.UnblockAllOn(
        reinterpret_cast<intptr_t>(threads[thread].back().get()));
  }
  if (!thread_info.has_value()) {
    return false;
  }
  const bool created = std::holds_alternative<CreatedThreadInfo>(*thread_info);
  std::visit(Overloads{[this, thread](CreatedThreadInfo& info) {
                         const int id =
                             -static_cast<int>(current_max_thread_id);
                         auto& report = attempt_session->report;
                         report.operations.emplace_back(
                             id, 0, threads.size(), report.ordering.size(),
                             threads[thread].back()->GetId());
                         threads.emplace_back();
                         StartLogicalThreadTls(threads.size() - 1);
                         if (wmm::wmm_enabled) {
                           wmm::ExecutionGraph::GetInstance().OnThreadCreated(
                               thread, threads.size() - 1);
                         }
                         threads.back().emplace_back(Coro<void*>::New(
                             [info](void* v) -> ValueWrapper {
                               pthread_exit(info.function(v));
                             },
                             nullptr, std::make_shared<std::tuple<>>(),
                             &PrintThreadArgs, info.name, id));
                         ++logical_thread_count;

                         report.events.emplace_back(
                             id, DualHistoryEventKind::OrdinaryInvoke);
                       },
                       [this, thread](JoinThreadInfo& info) {
                         if (joined_threads.contains(info.thread_id)) {
                           *info.result = ESRCH;
                           return;
                         }
                         for (const auto& [waiter, pending] : join_pairs) {
                           if (pending.thread_id == info.thread_id) {
                             *info.result = EINVAL;
                             return;
                           }
                         }
                         const auto& target = threads[info.thread_id].back();
                         using Mode = JoinThreadInfo::Mode;
                         if (target->IsReturned()) {
                           CompleteJoin(thread, info);
                         } else if (info.mode == Mode::Try) {
                           *info.result = EBUSY;
                         } else if (info.mode == Mode::Poll) {
                           *info.result = ETIMEDOUT;
                         } else {
                           join_pairs.emplace(thread, info);
                           if (info.mode == Mode::Timed) {
                             threads[thread].back()->SetBlocked(
                                 {reinterpret_cast<intptr_t>(target.get()), 0},
                                 true);
                           }
                         }
                       }},
             *thread_info);
  thread_info.reset();
  return created;
}

}  // namespace ltest
