#include <dlfcn.h>
#include <pthread.h>

#include <map>

#include "runtime/include/value_wrapper.h"
#include "runtime/include/verifying.h"
DEFINE_bool(discover, false,
            "Invoke target main once without schedule exploration");
using namespace ltest;
namespace spec {

struct FireAndForgetOptionsOverride {
  static ltest::DefaultOptions GetOptions() {
    return {.threads = 1,
            .tasks = 100000000,
            .switches = 100000000,
            .rounds = 10000,
            .verbose = false,
            .strategy = "pct",
            .weights = "",
            .save_report = false};
  }
};

static int test_argc;
static char **test_argv;

std::tuple<int, char **> genMainArgs(size_t thread_num) {
  assert(thread_num == 0);
  return {test_argc, test_argv};
}

}  // namespace spec

extern "C" int test_main(int argc, char *argv[]);

extern "C" void exit(int status) noexcept {
  if (ltest_initialized && ltest_coro_ctx && attempt_session) {
    // Native exit would destroy sched_ctx while the scheduler is suspended.
    {
      SchedCtxGuard guard;
      if (status != 0)
        SetTestFailure("target called exit(" + std::to_string(status) + ")");
      attempt_session->exit_requested = true;
    }
    CoroYield();
    __builtin_unreachable();
  }
  auto native = reinterpret_cast<decltype(&exit)>(dlsym(RTLD_NEXT, "exit"));
  native(status);
  __builtin_unreachable();
}

class Test {
 public:
  int Main(int argc, char *argv[]) {
    const int result = test_main(argc, argv);
    {
      SchedCtxGuard guard;
      if (result != 0)
        SetTestFailure("target main returned " + std::to_string(result));
      attempt_session->main_returned = true;
    }
    pthread_exit(nullptr);
  }
};

target_method(spec::genMainArgs, int, Test, Main, int, char **);

extern "C" int ltest_main(int argc, char *argv[]) {
  SetOpts(spec::FireAndForgetOptionsOverride::GetOptions());
  gflags::ParseCommandLineFlags(&argc, &argv, true);
  if (FLAGS_discover) return test_main(argc, argv);
  SetFiberStackSize(8 * 1024 * 1024);
  ltest_initialized = true;
  spec::test_argc = argc;
  spec::test_argv = argv;
  Opts opts = ParseOpts();

  logger_init(opts.verbose);

  auto strategy = MakeStrategy<Test, OnlyOneTaskPerThreadVerifier>(
      opts, task_builders, []() { return std::make_unique<Test>(); });
  // Only the launcher-owned wrapper is constructed here. Target main
  // runs as the first logical task.
  strategy->UseSchedulerTlsForTargetConstruction();
  auto run_once = [&] {
    PrettyPrinter pretty_printer;
    auto scheduler = MakeScheduler(nullptr, opts, *strategy, pretty_printer);
    TrapRun(std::move(scheduler), pretty_printer);
  };
  return RunStrategyRounds(opts, *strategy, run_once);
}
