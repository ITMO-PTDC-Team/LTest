#pragma once

#include <pthread.h>

#include <atomic>
#include <boost/context/stack_context.hpp>
#include <vector>

#include "../include/debugger.h"

namespace ltest {

struct robust_mutex;

// Resume native cleanup only after switching away from this TLS. A cleanup
// yield hands execution back to the scheduler until the next logical resume.
class DonorTls {
 public:
  explicit DonorTls(std::size_t logical_id);
  DonorTls(const DonorTls&) = delete;
  DonorTls& operator=(const DonorTls&) = delete;
  void WaitUntilParked() {
    if (!debug_registered_) FinishStartup();
  }
  [[nodiscard]] void* ThreadPointer() const;
  [[nodiscard]] long KernelTid() const { return debug_.donor_tid; }
  DebugThread& DebugInfo() { return debug_; }
  void RequestCleanup();
  bool CleanupRequested() const { return cleanup_requested_; }
  bool ResumeCleanup();
  void TrackRobustMutex(robust_mutex& mutex);
  void UntrackRobustMutex(robust_mutex& mutex);
  boost::context::stack_context AcquireStack(std::size_t bytes);
  bool ReleaseStack(const boost::context::stack_context& stack) noexcept;
  static bool YieldCleanup();
  static bool IsCleaningUp() { return zombie_ != nullptr; }

 private:
  enum State { Starting, Parked, Running, Yielded };
  static void* Start(void* argument);
  static thread_local DonorTls* zombie_;
  void SetState(State next);
  void WaitWhile(State expected);
  void FinishStartup();

  std::atomic<int> state_{Starting};
  pthread_t handle_{};
  void* pointer_ = nullptr;
  bool cleanup_requested_ = false;
  boost::context::stack_context stack_{};
  std::size_t native_mapping_size_ = 0;
  bool stack_in_use_ = false;
  bool debug_registered_ = false;
  DebugThread debug_;
  std::vector<robust_mutex*> held_robust_mutexes_;
};

}  // namespace ltest
