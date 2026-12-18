#include "include/fork_round.h"

#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

#include <cerrno>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <memory>
#include <span>
#include <stdexcept>
#include <type_traits>

#include "include/coro_ctx_guard.h"
#include "include/lib.h"
#include "include/wmm/wmm.h"

namespace ltest {
namespace {
struct AttemptOutput {
  size_t report_size = 0;
  int result = Success;
};

// Only controller metadata crosses the fork boundary.
struct Writer {
  std::vector<std::uint8_t> bytes;

  template <class T>
    requires(std::is_integral_v<T> || std::is_enum_v<T>)
  void Write(T value) {
    auto* data = reinterpret_cast<const std::uint8_t*>(&value);
    bytes.insert(bytes.end(), data, data + sizeof(value));
  }

  void Write(const std::string& value) {
    Write(value.size());
    bytes.insert(bytes.end(), value.begin(), value.end());
  }

  void Write(const OperationDescription& op) {
    Fields(op.id, op.builder, op.thread, op.creation_step, op.creator,
           op.progress_methods);
  }

  void Write(const EventDescription& event) {
    Fields(event.operation, event.kind, event.text);
  }

  void Write(const ScheduleAction& action) {
    const auto* expiration = std::get_if<ExpireWait>(&action);
    Write(expiration != nullptr);
    if (expiration)
      Fields(expiration->operation, expiration->sequence);
    else
      Write(std::get<int>(action));
  }

  template <class T>
  void Write(const std::vector<T>& values) {
    Write(values.size());
    for (const auto& value : values) Write(value);
  }

  template <class... T>
  void Fields(const T&... values) {
    (Write(values), ...);
  }
};

struct Reader {
  std::span<const std::uint8_t> bytes;
  size_t position = 0;

  void Check(size_t size) const {
    if (size > bytes.size() - position)
      throw std::runtime_error("truncated attempt metadata");
  }

  template <class T>
    requires(std::is_integral_v<T> || std::is_enum_v<T>)
  void Read(T& value) {
    Check(sizeof(value));
    std::memcpy(&value, bytes.data() + position, sizeof(value));
    position += sizeof(value);
  }

  void Read(std::string& value) {
    size_t size;
    Read(size);
    Check(size);
    value.assign(reinterpret_cast<const char*>(bytes.data() + position), size);
    position += size;
  }

  void Read(OperationDescription& op) {
    Fields(op.id, op.builder, op.thread, op.creation_step, op.creator,
           op.progress_methods);
  }

  void Read(EventDescription& event) {
    Fields(event.operation, event.kind, event.text);
  }

  void Read(ScheduleAction& action) {
    bool expiration;
    Read(expiration);
    if (expiration) {
      ExpireWait value;
      Fields(value.operation, value.sequence);
      action = value;
    } else {
      int operation;
      Read(operation);
      action = operation;
    }
  }

  template <class T>
  void Read(std::vector<T>& values) {
    size_t count;
    Read(count);
    Check(count);
    values.resize(count);
    for (auto& value : values) Read(value);
  }

  template <class... T>
  void Fields(T&... values) {
    (Read(values), ...);
  }

  void Finish() const {
    if (position != bytes.size())
      throw std::runtime_error("trailing attempt metadata");
  }
};

std::vector<std::uint8_t> EncodeReport(const AttemptReport& q) {
  Writer w;
  w.Fields(q.operations, q.ordering, q.events);
  return std::move(w.bytes);
}

AttemptReport DecodeReport(std::span<const std::uint8_t> bytes) {
  Reader r{bytes};
  AttemptReport q;
  r.Fields(q.operations, q.ordering, q.events);
  r.Finish();
  return q;
}

AttemptReport Fail(const std::string& message) {
  AttemptReport report;
  report.result = InfrastructureFailure;
  std::cerr << "LTest infrastructure failure: " << message << '\n';
  return report;
}

void FlushOutput() {
  std::cout.flush();
  std::cerr.flush();
  std::fflush(nullptr);
}

[[noreturn]] void ExitWorker(bool abandon_threads = false) {
  // Suspended threads can still hold locks on open streams.
  if (!abandon_threads) FlushOutput();
  // Deliberately skip atexit handlers and static destructors: an attempt may
  // leave suspended target fibers and parked TLS donors. Reclaim that state
  // with the child process instead of running process-wide teardown here.
  _exit(Success);
}

}  // namespace

ForkAttemptRunner::ForkAttemptRunner() : buffer_(sizeof(AttemptOutput)) {
  std::construct_at(static_cast<AttemptOutput*>(buffer_.fixed));
}

AttemptReport ForkAttemptRunner::Run(const AttemptRequest& request,
                                     unsigned c_rand_seed,
                                     bool report_on_success,
                                     const std::function<void()>& run,
                                     bool save_report) {
  SchedCtxGuard guard;
  try {
    // The parent resets the output before fork and reads it after waitpid.
    auto& output = *static_cast<AttemptOutput*>(buffer_.fixed);
    output = {};
    FlushOutput();

    const pid_t child = fork();
    if (child < 0) return Fail("fork failed");

    if (!child) {
      std::srand(c_rand_seed);

      try {
        AttemptReport report;
        AttemptSession session{.request = request,
                               .report = report,
                               .report_on_success = report_on_success,
                               .save_report = save_report};
        attempt_session = &session;
        if (wmm::wmm_enabled)
          wmm::ExecutionGraph::GetInstance().Seed(c_rand_seed);
        run();

        if (report_on_success || (save_report && report.result != Success)) {
          auto bytes = EncodeReport(report);
          buffer_.Reserve(bytes.size());
          std::memcpy(buffer_.mapping, bytes.data(), bytes.size());
          output.report_size = bytes.size();
        } else if (!save_report && IsTargetFailure(report.result) &&
                   !MeaningfulFailure(report)) {
          if (report.result == Deadlock)
            report.result = Success;
          else
            report.result = Fail("target failure outside a started operation").result;
        }
        output.result = report.result;
        // An explicit exit leaves the caller suspended as well.
        ExitWorker(session.exit_requested
                       ? logical_thread_count > 1
                       : session.main_returned && logical_thread_count != 0);
      } catch (const std::exception& error) {
        output.result = Fail(error.what()).result;
        ExitWorker();
      }
    }

    int status = 0;
    pid_t waited;
    do {
      waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);

    if (waited < 0) {
      return Fail("waiting for child failed");
    }
    if (WIFSIGNALED(status))
      return Fail("child signal=" + std::to_string(WTERMSIG(status)));
    if (!WIFEXITED(status)) return Fail("child did not exit normally");

    if (WEXITSTATUS(status) != Success)
      return Fail("child exited without a verdict");
    const size_t size = output.report_size;
    AttemptReport report;
    if (size > 0) {
      if (size > buffer_.capacity) {
        struct stat info{};
        if (fstat(buffer_.fd, &info)) return Fail("reading memfd size failed");
        const auto file_size = static_cast<size_t>(info.st_size);
        if (file_size < buffer_.offset || file_size - buffer_.offset < size)
          return Fail("invalid report size");
        buffer_.Map(file_size - buffer_.offset);
      }
      report = DecodeReport(
          {static_cast<const std::uint8_t*>(buffer_.mapping), size});
    }
    report.result = output.result;
    return report;
  } catch (const std::exception& error) {
    return Fail(error.what());
  }
}

}  // namespace ltest
