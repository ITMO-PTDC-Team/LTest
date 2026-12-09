#pragma once

#include <functional>

#include "attempt.h"
#include "shared_buffer.h"

namespace ltest {
// Each attempt forks a fresh worker. Only the report buffer is reused.
class ForkAttemptRunner {
 public:
  ForkAttemptRunner();

  AttemptReport Run(const AttemptRequest& request, unsigned c_rand_seed,
                    bool report_on_success, const std::function<void()>& run,
                    bool save_report = true);

 private:
  Buffer buffer_;
};

}  // namespace ltest
