#pragma once
#include <cerrno>
#include <iostream>
#include <memory_resource>
#include <mutex>
#include <variant>

#include "../context/donor_tls.h"
#include "block_manager.h"
#include "lib.h"
#include "thread_tls.h"
#include "verifying_macro.h"

namespace ltest {

struct mutex {
  as_atomic void lock() { Lock(false); }

  as_atomic bool try_lock() {
    if (locked) {
      CoroCtxGuard guard;
      CoroYield();
      return false;
    }
    locked = 1;
    {
      CoroCtxGuard guard;
      CoroYield();
    }
    return true;
  }

  as_atomic bool timed_lock() { return Lock(true); }

  as_atomic void unlock() {
    locked = 0;
    // To have the ability schedule any coroutine.
    block_manager.UnblockAllOn(addr());
    {
      CoroCtxGuard guard;
      CoroYieldOrContinue();
    }
  }

 private:
  as_atomic bool Lock(bool timed) {
    while (locked) {
      CoroCtxGuard guard;
      this_coro->SetBlocked(state(), timed);
      CoroYield();
      if (timed && this_coro->WasTimedOut()) return false;
    }
    locked = 1;
    {
      CoroCtxGuard guard;
      CoroYieldOrContinue();
    }
    return true;
  }

  [[nodiscard]] std::intptr_t addr() const {
    return reinterpret_cast<std::intptr_t>(&locked);
  }

  [[nodiscard]] BlockState state() const { return {addr(), locked}; }

  int locked{0};

  friend struct condition_variable;
};

struct recursive_mutex {
  as_atomic void lock() { Lock(false); }

  as_atomic bool try_lock() {
    if (owner_ == this_thread_id) {
      ++depth_;
      return true;
    }
    if (owner_ != -1) {
      CoroCtxGuard guard;
      CoroYield();
      return false;
    }
    owner_ = this_thread_id;
    depth_ = 1;
    return true;
  }

  as_atomic bool timed_lock() { return Lock(true); }

  as_atomic void unlock() {
    assert(owner_ == this_thread_id);
    if (--depth_ == 0) {
      owner_ = -1;
      block_manager.UnblockAllOn(addr());
    }
  }

 private:
  as_atomic bool Lock(bool timed) {
    if (owner_ == this_thread_id) {
      ++depth_;
      return true;
    }
    while (owner_ != -1) {
      CoroCtxGuard guard;
      this_coro->SetBlocked(state(), timed);
      CoroYield();
      if (timed && this_coro->WasTimedOut()) return false;
    }
    owner_ = this_thread_id;
    depth_ = 1;
    return true;
  }

  [[nodiscard]] std::intptr_t addr() const {
    return reinterpret_cast<std::intptr_t>(&owner_);
  }

  [[nodiscard]] BlockState state() const { return {addr(), owner_}; }

  int owner_{-1};
  unsigned int depth_{0};
};

struct robust_mutex {
  enum class LockMode { Wait, Try, Timed };

  explicit robust_mutex(int type) : type_(type) {}

  int lock(LockMode mode = LockMode::Wait) {
    if (owner_ == this_thread_id && type_ == PTHREAD_MUTEX_RECURSIVE) {
      ++depth_;
      return 0;
    }
    if (owner_ != -1 && mode == LockMode::Try) return EBUSY;
    if (owner_ == this_thread_id && type_ == PTHREAD_MUTEX_ERRORCHECK) {
      return EDEADLK;
    }
    const bool timed = mode == LockMode::Timed;
    while (owner_ != -1) {
      this_coro->SetBlocked({addr(), owner_}, timed);
      CoroCtxGuard guard;
      CoroYield();
      if (timed && this_coro->WasTimedOut()) return ETIMEDOUT;
    }
    if (state_ == State::Unrecoverable) return ENOTRECOVERABLE;
    GetLogicalThreadTls(this_thread_id).TrackRobustMutex(*this);
    owner_ = this_thread_id;
    depth_ = 1;
    const bool owner_died = state_ == State::OwnerDied;
    if (owner_died) state_ = State::Inconsistent;
    CoroCtxGuard guard;
    CoroYield();
    return owner_died ? EOWNERDEAD : 0;
  }

  int unlock() {
    if (owner_ != this_thread_id) return EPERM;
    if (--depth_ == 0) {
      GetLogicalThreadTls(this_thread_id).UntrackRobustMutex(*this);
      if (state_ == State::Inconsistent) state_ = State::Unrecoverable;
      Release();
      CoroCtxGuard guard;
      CoroYield();
    }
    return 0;
  }

  int consistent() {
    if (owner_ != this_thread_id || state_ != State::Inconsistent) return EINVAL;
    state_ = State::Consistent;
    return 0;
  }

  bool IsLocked() const { return owner_ != -1; }

 private:
  friend class DonorTls;

  void OnOwnerExit() {
    assert(IsLocked());
    state_ = State::OwnerDied;
    depth_ = 0;
    Release();
  }

  void Release() {
    owner_ = -1;
    block_manager.UnblockAllOn(addr());
  }

  std::intptr_t addr() const { return reinterpret_cast<std::intptr_t>(&owner_); }

  enum class State { Consistent, OwnerDied, Inconsistent, Unrecoverable };
  State state_ = State::Consistent;
  int type_;
  int owner_ = -1;
  unsigned int depth_ = 0;
};

struct condition_variable {
  // Accepts both mutexes and std::unique_lock wrappers.
  template <typename Mutex>
  as_atomic void wait(Mutex &lock) {
    Wait(lock, false);
  }

  template <typename Mutex>
  as_atomic bool timed_wait(Mutex &lock, bool poll = false) {
    return Wait(lock, true, poll);
  }

  as_atomic void notify_one() { block_manager.UnblockOn(addr(), 1); }

  as_atomic void notify_all() { block_manager.UnblockAllOn(addr()); }

 private:
  template <typename Mutex>
  as_atomic bool Wait(Mutex &lock, bool timed, bool poll = false) {
    // Register before unlock() can yield, for both ordinary and timed waits.
    if (!poll) this_coro->SetBlocked({addr(), 1}, timed);
    lock.unlock();
    {
      CoroCtxGuard guard;
      CoroYieldOrContinue();
    }
    // Reacquiring can block and overwrite the coroutine's last wait outcome.
    const bool notified = !poll && !this_coro->WasTimedOut();
    lock.lock();
    return notified;
  }

  [[nodiscard]] std::intptr_t addr() const {
    return reinterpret_cast<std::intptr_t>(&wait_queue_);
  }

  int wait_queue_{0};
};

/**
 *
 * shared_mutex is an advanced implementation with queues:
 *
 * Uses two condition_variables:
 * write_entered_ - to wait for the writer to log in
 * no_readers_ - to wait for readers to finish
 *
 * Be honest with the writers (FIFO)
 */
struct shared_mutex {
  as_atomic void lock() {
    std::unique_lock lock{mutex_};
    while (has_write()) {
      write_entered_.wait(lock);
    }
    write_ = this_thread_id;
    while (reader_count_ > 0) {
      no_readers_.wait(lock);
    }
  }
  as_atomic bool try_lock() {
    std::unique_lock lock{mutex_, std::try_to_lock};
    if (!lock.owns_lock() || has_write() || reader_count_ > 0) {
      return false;
    }
    write_ = this_thread_id;
    return true;
  }

  as_atomic bool timed_lock() {
    if (!mutex_.timed_lock()) return false;
    std::unique_lock lock{mutex_, std::adopt_lock};
    while (has_write()) {
      if (!write_entered_.timed_wait(lock)) return false;
    }
    write_ = this_thread_id;
    while (reader_count_ > 0) {
      if (!no_readers_.timed_wait(lock)) {
        // Release the writer reservation before waking competing waiters.
        write_ = -1;
        write_entered_.notify_all();
        return false;
      }
    }
    return true;
  }
  // in pthread api, unlock_shared calls under the hood unlock()
  as_atomic void unlock() {
    std::unique_lock lock{mutex_};
    if (write_ == this_thread_id) {
      write_ = -1;
      write_entered_.notify_all();
    }
    else {
      --reader_count_;
      if (has_write() && reader_count_ == 0) {
        no_readers_.notify_one();
      }
    }
  }

  as_atomic void lock_shared() {
    std::unique_lock lock{mutex_};
    while (has_write()) {
      write_entered_.wait(lock);
    }
    ++reader_count_;
  }
  as_atomic bool try_lock_shared() {
    std::unique_lock lock{mutex_, std::try_to_lock};
    if (!lock.owns_lock() || has_write()) {
      return false;
    }
    ++reader_count_;
    return true;
  }

  as_atomic bool timed_lock_shared() {
    if (!mutex_.timed_lock()) return false;
    std::unique_lock lock{mutex_, std::adopt_lock};
    while (has_write()) {
      if (!write_entered_.timed_wait(lock)) return false;
    }
    ++reader_count_;
    return true;
  }
  as_atomic void unlock_shared() {
    unlock();
  }

 private:
  [[nodiscard]] bool has_write() const { return write_ != -1ull; }
  int reader_count_{0};
  size_t write_ = -1;

  condition_variable write_entered_;
  condition_variable no_readers_;

  mutex mutex_;
};

inline std::pmr::monotonic_buffer_resource pthread_mock_resource(1000);
inline std::pmr::unordered_map<pthread_mutex_t *,
                               std::variant<mutex, recursive_mutex>>
    mutexes(&pthread_mock_resource);
inline std::pmr::unordered_map<pthread_mutex_t *, robust_mutex> robust_mutexes(
    &pthread_mock_resource);
inline std::pmr::unordered_map<pthread_rwlock_t *,
                               std::variant<shared_mutex>>
    shared_mutexes(&pthread_mock_resource);
inline std::pmr::unordered_map<pthread_cond_t *, condition_variable>
    cond_variables(&pthread_mock_resource);

}  // namespace ltest
