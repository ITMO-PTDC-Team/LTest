
#include <dlfcn.h>
#include <libsyscall_intercept_hook_point.h>
#include <pthread.h>
#include <sched.h>
#include <sys/prctl.h>
#include <sys/syscall.h>

#include <array>
#include <cassert>
#include <cerrno>
#include <cstring>
#include <set>
#include <unordered_map>
#include <utility>

#include "runtime/context/donor_tls.h"
#include "runtime/include/blocking_primitives.h"
#include "runtime/include/coro_ctx_guard.h"
#include "runtime/include/os_simulator.h"
#include "runtime/include/thread_tls.h"
using namespace ltest;

[[nodiscard]] bool ShouldUseMock() {
  return ltest_initialized && ltest_coro_ctx;
}

namespace {

// The C++ static initialization guard can call an intercepted mutex API.
#define RESOLVE_NATIVE_PTHREAD(name, native)                               \
  static constinit pthread_once_t once = PTHREAD_ONCE_INIT;                \
  static constinit decltype(&name) native = nullptr;                       \
  pthread_once(&once, [] {                                                 \
    native = reinterpret_cast<decltype(&name)>(dlsym(RTLD_NEXT, #name));   \
    assert(native);                                                        \
  })

#define PTHREAD_MOCK_INIT_ROUTINE(name, ...)                               \
  if (!ShouldUseMock()) {                                                  \
    RESOLVE_NATIVE_PTHREAD(name, native);                                  \
    return native(__VA_ARGS__);                                            \
  }                                                                        \
  ltest::SchedCtxGuard guard;

constexpr size_t kThreadNameSize = 16;
using ThreadName = std::array<char, kThreadNameSize>;

pthread_t ThreadHandle(uint64_t index) {
  // libstdc++ reserves a zero pthread handle for a default std::thread::id.
  return static_cast<pthread_t>(index + 1);
}

bool IsValidThreadHandle(pthread_t thread) {
  return thread != 0 && thread - 1 <= current_max_thread_id;
}

bool IsZeroTimeout(const timespec *timeout) {
  return timeout->tv_sec == 0 && timeout->tv_nsec == 0;
}

const ThreadName &InitialThreadName() {
  static const ThreadName initial_name = [] {
    ThreadName name{};
    const int result = prctl(PR_GET_NAME, name.data(), 0, 0, 0);
    assert(result == 0);
    return name;
  }();
  return initial_name;
}

// Only target execution changes this child-local registry. Names belong
// to logical threads, independently of their parked TLS donors.
std::unordered_map<pthread_t, ThreadName> thread_names;
std::set<pthread_t> detached_threads;

ThreadName *FindThreadName(pthread_t thread) {
  if (!IsValidThreadHandle(thread)) return nullptr;
  return &thread_names.try_emplace(thread, InitialThreadName()).first->second;
}

}  // namespace

extern int pthread_create(pthread_t *__restrict __newthread,
                          const pthread_attr_t *__restrict __attr,
                          void *(*__start_routine)(void *),
                          void *__restrict __arg) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_create, __newthread, __attr,
                            __start_routine, __arg)
  assert(!thread_info.has_value());
  const auto inherited = *FindThreadName(ThreadHandle(this_thread_id));
  std::string name = "NewThread";
  thread_info.emplace(CreatedThreadInfo(
      [__start_routine, __arg](void *) { return __start_routine(__arg); },
      name));
  current_max_thread_id++;
  *__newthread = ThreadHandle(current_max_thread_id);
  thread_names.emplace(*__newthread, inherited);
  if (__attr) {
    int detach_state;
    const int result = pthread_attr_getdetachstate(__attr, &detach_state);
    assert(result == 0);
    if (detach_state == PTHREAD_CREATE_DETACHED) {
      detached_threads.insert(*__newthread);
    }
  }
  {
    CoroCtxGuard coro_guard;
    CoroYield();
  }
  return 0;
}

static int JoinLogicalThread(pthread_t thread, void **retval,
                             JoinThreadInfo::Mode mode) {
  if (!IsValidThreadHandle(thread)) return ESRCH;
  if (detached_threads.contains(thread)) return EINVAL;
  const uint64_t index = thread - 1;
  if (index == static_cast<uint64_t>(this_thread_id)) {
    return mode == JoinThreadInfo::Mode::Try ? EBUSY : EDEADLK;
  }
  assert(!thread_info.has_value());
  int result = 0;
  thread_info.emplace(JoinThreadInfo{index, retval, mode, &result});
  {
    CoroCtxGuard coro_guard;
    CoroYield();
  }
  return result;
}

int pthread_join(pthread_t thread, void **retval) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_join, thread, retval)
  return JoinLogicalThread(thread, retval, JoinThreadInfo::Mode::Wait);
}

int pthread_tryjoin_np(pthread_t thread, void **retval) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_tryjoin_np, thread, retval)
  return JoinLogicalThread(thread, retval, JoinThreadInfo::Mode::Try);
}

int pthread_timedjoin_np(pthread_t thread, void **retval,
                         const timespec *timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_timedjoin_np, thread, retval, timeout)
  using Mode = JoinThreadInfo::Mode;
  if (!timeout) return JoinLogicalThread(thread, retval, Mode::Wait);
  if (timeout->tv_nsec < 0 || timeout->tv_nsec >= 1000000000) return EINVAL;
  const auto mode = IsZeroTimeout(timeout) ? Mode::Poll : Mode::Timed;
  return JoinLogicalThread(thread, retval, mode);
}

int pthread_detach(pthread_t thread) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_detach, thread)
  if (!IsValidThreadHandle(thread)) return ESRCH;
  return detached_threads.insert(thread).second ? 0 : EINVAL;
}

int pthread_cancel(pthread_t thread) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cancel, thread)
  // Cancellation requires unwinding the logical stack and running its
  // cleanup handlers. glibc only knows about the native donor thread.
  return IsValidThreadHandle(thread) ? ENOTSUP : ESRCH;
}

extern void pthread_exit(void *__retval) __attribute__((__noreturn__)) {
  if (ShouldUseMock()) {
    {
      SchedCtxGuard guard;
      this_coro->SetRetVal(ValueWrapper(__retval, GetDefaultCompator<void *>(),
                                        &GetThreadResultToString));
      if (!DonorTls::IsCleaningUp()) {
        assert(this_thread_id >= 0);
        GetLogicalThreadTls(this_thread_id).RequestCleanup();
        this_coro->Terminate();
      }
    }
    if (!DonorTls::IsCleaningUp()) {
      // Skip remaining stack destructors and pthread cleanup handlers.
      // The fiber stays suspended until _exit; TLS/key cleanup is scheduled.
      for (;;) CoroYield();
    }
  }
  RESOLVE_NATIVE_PTHREAD(pthread_exit, native);
  native(__retval);
  __builtin_unreachable();
}

pthread_t pthread_self() noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_self)
  return ThreadHandle(this_thread_id);
}

int pthread_getattr_np(pthread_t thread, pthread_attr_t *attr) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_getattr_np, thread, attr)
  if (!IsValidThreadHandle(thread)) return ESRCH;
  // Native pthread attributes do not describe scheduled fiber stacks.
  return ENOTSUP;
}

int pthread_getschedparam(pthread_t thread, int *policy,
                          struct sched_param *parameter) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_getschedparam, thread, policy, parameter)
  if (!IsValidThreadHandle(thread)) return ESRCH;
  // Logical threads currently use the default policy. Native priorities must
  // not replace the exploration strategy that schedules these threads.
  *policy = SCHED_OTHER;
  std::memset(parameter, 0, sizeof(*parameter));
  return 0;
}

int pthread_getaffinity_np(pthread_t thread, size_t size,
                           cpu_set_t *cpuset) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_getaffinity_np, thread, size, cpuset)
  if (!IsValidThreadHandle(thread)) return ESRCH;
  const long bytes =
      syscall_no_intercept(SYS_sched_getaffinity, 0, size, cpuset);
  if (bytes < 0) return -bytes;
  std::memset(reinterpret_cast<char *>(cpuset) + bytes, 0, size - bytes);
  return 0;
}

int pthread_setaffinity_np(pthread_t thread, size_t size,
                           const cpu_set_t *cpuset) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_setaffinity_np, thread, size, cpuset)
  // Ignore CPU pinning for logical threads.
  return IsValidThreadHandle(thread) ? 0 : ESRCH;
}

int pthread_setname_np(pthread_t thread, const char *name) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_setname_np, thread, name)
  const size_t length = strnlen(name, kThreadNameSize);
  if (length == kThreadNameSize) return ERANGE;
  auto *thread_name = FindThreadName(thread);
  if (!thread_name) return ESRCH;
  std::memcpy(thread_name->data(), name, length + 1);
  return 0;
}

int pthread_getname_np(pthread_t thread, char *name, size_t size) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_getname_np, thread, name, size)
  if (size < kThreadNameSize) return ERANGE;
  const auto *thread_name = FindThreadName(thread);
  if (!thread_name) return ESRCH;
  std::strcpy(name, thread_name->data());
  return 0;
}

template <class... Ts>
struct Overloads : Ts... {
  using Ts::operator()...;
};

static decltype(mutexes)::mapped_type &InsertMutex(pthread_mutex_t *__mutex,
                                                   int type) {
  auto it = mutexes.find(__mutex);
  if (it == mutexes.end()) {
    const bool is_recursive = type == PTHREAD_MUTEX_RECURSIVE_NP;
    if (is_recursive) {
      it = mutexes.emplace(__mutex, recursive_mutex()).first;
    } else {
      it = mutexes.emplace(__mutex, mutex()).first;
    }
  }
  return it->second;
}

static decltype(mutexes)::mapped_type &FindOrInsertMutex(
    pthread_mutex_t *__mutex) {
  auto it = mutexes.find(__mutex);
  if (it != mutexes.end()) return it->second;
  // Only lazy discovery may inspect storage for a static initializer.
  return InsertMutex(__mutex, __mutex->__data.__kind);
}

static decltype(mutexes)::mapped_type &FindMutex(pthread_mutex_t *__mutex,
                                                 const std::string &message) {
  // std::cerr << "inserted" << "\n";
  auto it = mutexes.find(__mutex);
  if (it == mutexes.end()) {
    throw ltest::TestFailure(message);
  }
  return it->second;
}

static robust_mutex *FindRobustMutex(pthread_mutex_t *mutex) {
  auto it = robust_mutexes.find(mutex);
  return it == robust_mutexes.end() ? nullptr : &it->second;
}

extern int pthread_mutex_init(pthread_mutex_t *__mutex,
                              const pthread_mutexattr_t *__mutexattr) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_init, __mutex, __mutexattr)
  int type = PTHREAD_MUTEX_DEFAULT;
  if (__mutexattr != nullptr) {
    const int result = pthread_mutexattr_gettype(__mutexattr, &type);
    assert(result == 0);
    int robustness;
    const int robust_result = pthread_mutexattr_getrobust(__mutexattr, &robustness);
    assert(robust_result == 0);
    if (robustness == PTHREAD_MUTEX_ROBUST) {
      robust_mutexes.try_emplace(__mutex, type);
      return 0;
    }
  }
  InsertMutex(__mutex, type);
  return 0;
}

/* Destroy a mutex.  */
extern int pthread_mutex_destroy(pthread_mutex_t *__mutex) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_destroy, __mutex)
  if (const auto *robust = FindRobustMutex(__mutex); robust && robust->IsLocked())
    return EBUSY;
  mutexes.erase(__mutex);
  robust_mutexes.erase(__mutex);
  return 0;
}

int pthread_mutex_consistent(pthread_mutex_t *mutex) noexcept {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_consistent, mutex)
  auto *robust = FindRobustMutex(mutex);
  return robust ? robust->consistent() : EINVAL;
}

/* Try locking a mutex.  */
extern int pthread_mutex_trylock(pthread_mutex_t *__mutex) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_trylock, __mutex)
  if (auto *robust = FindRobustMutex(__mutex))
    return robust->lock(robust_mutex::LockMode::Try);
  auto &it = FindOrInsertMutex(__mutex);
  return std::visit(Overloads{[](auto &a) {
                      bool res = a.try_lock();
                      if (res) {
                        return 0;
                      }
                      return EBUSY;
                    }},
                    it);
}

/* Lock a mutex.  */
extern int pthread_mutex_lock(pthread_mutex_t *__mutex) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_lock, __mutex)
  if (auto *robust = FindRobustMutex(__mutex)) return robust->lock();
  auto &it = FindOrInsertMutex(__mutex);
  return std::visit(Overloads{[](auto &a) {
                      a.lock();
                      return 0;
                    }},
                    it);
}

static bool IsSupportedClock(clockid_t clock) {
  return clock == CLOCK_REALTIME || clock == CLOCK_MONOTONIC;
}

static int MutexTimedLock(pthread_mutex_t *mutex, const timespec *timeout) {
  if (auto *robust = FindRobustMutex(mutex)) {
    const int result = robust->lock(robust_mutex::LockMode::Try);
    if (result != EBUSY) return result;
    if (timeout->tv_nsec < 0 || timeout->tv_nsec >= 1000000000) return EINVAL;
    if (IsZeroTimeout(timeout)) return ETIMEDOUT;
    return robust->lock(robust_mutex::LockMode::Timed);
  }
  auto &lock = FindOrInsertMutex(mutex);
  const bool acquired = std::visit([](auto &a) { return a.try_lock(); }, lock);
  if (acquired) return 0;
  if (timeout->tv_nsec < 0 || timeout->tv_nsec >= 1000000000) return EINVAL;
  if (IsZeroTimeout(timeout)) return ETIMEDOUT;
  return std::visit([](auto &a) { return a.timed_lock(); }, lock) ? 0
                                                                  : ETIMEDOUT;
}

extern int pthread_mutex_timedlock(pthread_mutex_t *__restrict mutex,
                                   const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_timedlock, mutex, timeout)
  return MutexTimedLock(mutex, timeout);
}

extern int pthread_mutex_clocklock(pthread_mutex_t *__restrict mutex,
                                   clockid_t clock,
                                   const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_clocklock, mutex, clock, timeout)
  if (!IsSupportedClock(clock)) return EINVAL;
  return MutexTimedLock(mutex, timeout);
}

/* Unlock a mutex.  */
extern int pthread_mutex_unlock(pthread_mutex_t *__mutex) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_mutex_unlock, __mutex)
  if (auto *robust = FindRobustMutex(__mutex)) return robust->unlock();
  auto &it = FindMutex(__mutex, "unlock called before lock");
  return std::visit(Overloads{[](auto &a) {
                      a.unlock();
                      return 0;
                    }},
                    it);
}

// we need to call this cond method in almost each cond function, because
// mutex can be initialized by macros
static decltype(cond_variables)::mapped_type &InsertCond(pthread_cond_t *cond) {
  // std::cerr << "inserted" << "\n";
  auto it = cond_variables.find(cond);
  if (it == cond_variables.end()) {
    it = cond_variables.emplace(cond, ltest::condition_variable()).first;
  }
  return it->second;
}

extern int pthread_cond_init(
    pthread_cond_t *__restrict __cond,
    const pthread_condattr_t *__restrict __cond_attr) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_init, __cond, __cond_attr)
  return 0;
}

/* Destroy condition variable COND.  */
extern int pthread_cond_destroy(pthread_cond_t *__cond) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_destroy, __cond)
  cond_variables.erase(__cond);
  return 0;
}

extern int pthread_cond_signal(pthread_cond_t *__cond) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_signal, __cond)
  auto &c = InsertCond(__cond);
  c.notify_one();
  return 0;
}

extern int pthread_cond_broadcast(pthread_cond_t *__cond) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_broadcast, __cond)
  auto &c = InsertCond(__cond);
  c.notify_all();
  return 0;
}

static int CondWait(pthread_cond_t *cond, pthread_mutex_t *mutex,
                    const timespec *timeout = nullptr) {
  if (timeout && (timeout->tv_nsec < 0 || timeout->tv_nsec >= 1000000000))
    return EINVAL;
  auto &state = InsertCond(cond);
  const auto wait = [&](auto &lock) {
    if (timeout)
      return state.timed_wait(lock, IsZeroTimeout(timeout)) ? 0 : ETIMEDOUT;
    state.wait(lock);
    return 0;
  };
  if (auto *robust = FindRobustMutex(mutex)) {
    struct ConditionLock {
      robust_mutex &mutex;
      int result = 0;
      void lock() { result = mutex.lock(); }
      void unlock() { mutex.unlock(); }
    } lock{*robust};
    const int result = wait(lock);
    return lock.result ? lock.result : result;
  }
  return std::visit(wait, FindOrInsertMutex(mutex));
}

extern int pthread_cond_wait(pthread_cond_t *__restrict cond,
                             pthread_mutex_t *__restrict mutex) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_wait, cond, mutex)
  return CondWait(cond, mutex);
}

extern int pthread_cond_timedwait(pthread_cond_t *__restrict cond,
                                  pthread_mutex_t *__restrict mutex,
                                  const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_timedwait, cond, mutex, timeout)
  return CondWait(cond, mutex, timeout);
}

extern int pthread_cond_clockwait(pthread_cond_t *__restrict cond,
                                  pthread_mutex_t *__restrict mutex,
                                  clockid_t clock,
                                  const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_cond_clockwait, cond, mutex, clock, timeout)
  if (!IsSupportedClock(clock)) return EINVAL;
  return CondWait(cond, mutex, timeout);
}

static decltype(shared_mutexes)::mapped_type &InsertSharedLock(
    pthread_rwlock_t *lock) {
  auto it = shared_mutexes.find(lock);
  if (it == shared_mutexes.end()) {
    it = shared_mutexes.emplace(lock, ltest::shared_mutex()).first;
  }
  return it->second;
}

extern int pthread_rwlock_init(
    pthread_rwlock_t *__restrict __rwlock,
    const pthread_rwlockattr_t *__restrict __attr) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_init, __rwlock, __attr)
  return 0;
}

/* Destroy read-write lock RWLOCK.  */
extern int pthread_rwlock_destroy(pthread_rwlock_t *__rwlock) __THROW {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_destroy, __rwlock)
  shared_mutexes.erase(__rwlock);
  return 0;
}

/* Acquire read lock for RWLOCK.  */
extern int pthread_rwlock_rdlock(pthread_rwlock_t *__rwlock) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_rdlock, __rwlock)
  auto &it = InsertSharedLock(__rwlock);
  return std::visit(Overloads{[](auto &a) {
                      a.lock_shared();
                      return 0;
                    }},
                    it);
}

/* Try to acquire read lock for RWLOCK.  */
extern int pthread_rwlock_tryrdlock(pthread_rwlock_t *__rwlock) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_tryrdlock, __rwlock)
  auto &it = InsertSharedLock(__rwlock);
  return std::visit(
      Overloads{[](auto &a) { return a.try_lock_shared() ? 0 : EBUSY; }}, it);
}

/* Acquire write lock for RWLOCK.  */
extern int pthread_rwlock_wrlock(pthread_rwlock_t *__rwlock) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_wrlock, __rwlock)
  auto &it = InsertSharedLock(__rwlock);
  return std::visit(Overloads{[](auto &a) {
                      a.lock();
                      return 0;
                    }},
                    it);
}

/* Try to acquire write lock for RWLOCK.  */
extern int pthread_rwlock_trywrlock(pthread_rwlock_t *__rwlock) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_trywrlock, __rwlock)
  auto &it = InsertSharedLock(__rwlock);
  return std::visit(Overloads{[](auto &a) { return a.try_lock() ? 0 : EBUSY; }},
                    it);
}

static int RwlockTimedLock(pthread_rwlock_t *rwlock, const timespec *timeout,
                           bool reader) {
  auto &lock = InsertSharedLock(rwlock);
  const bool acquired = std::visit(
      [reader](auto &a) { return reader ? a.try_lock_shared() : a.try_lock(); },
      lock);
  if (acquired) return 0;
  if (timeout->tv_nsec < 0 || timeout->tv_nsec >= 1000000000) return EINVAL;
  if (IsZeroTimeout(timeout)) return ETIMEDOUT;
  const bool locked = std::visit(
      [reader](auto &a) {
        return reader ? a.timed_lock_shared() : a.timed_lock();
      },
      lock);
  return locked ? 0 : ETIMEDOUT;
}

extern int pthread_rwlock_timedrdlock(pthread_rwlock_t *__restrict rwlock,
                                      const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_timedrdlock, rwlock, timeout)
  return RwlockTimedLock(rwlock, timeout, true);
}

extern int pthread_rwlock_timedwrlock(pthread_rwlock_t *__restrict rwlock,
                                      const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_timedwrlock, rwlock, timeout)
  return RwlockTimedLock(rwlock, timeout, false);
}

extern int pthread_rwlock_clockrdlock(pthread_rwlock_t *__restrict rwlock,
                                      clockid_t clock,
                                      const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_clockrdlock, rwlock, clock, timeout)
  if (!IsSupportedClock(clock)) return EINVAL;
  return RwlockTimedLock(rwlock, timeout, true);
}

extern int pthread_rwlock_clockwrlock(pthread_rwlock_t *__restrict rwlock,
                                      clockid_t clock,
                                      const timespec *__restrict timeout) {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_clockwrlock, rwlock, clock, timeout)
  if (!IsSupportedClock(clock)) return EINVAL;
  return RwlockTimedLock(rwlock, timeout, false);
}

/* Unlock RWLOCK.  */
extern int pthread_rwlock_unlock(pthread_rwlock_t *__rwlock) __THROWNL {
  PTHREAD_MOCK_INIT_ROUTINE(pthread_rwlock_unlock, __rwlock)
  auto &it = InsertSharedLock(__rwlock);
  return std::visit(Overloads{[](auto &a) {
                      a.unlock();
                      return 0;
                    }},
                    it);
}

// omit implementation
extern int pthread_getcpuclockid(pthread_t __thread_id,
                                 __clockid_t *__clock_id) __THROW {
  return 0;
}
