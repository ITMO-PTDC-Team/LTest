#include <linux/futex.h>
#include <sys/syscall.h>
#include <unistd.h>

#include <atomic>
#include <cassert>
#include <cerrno>
#include <cstdint>
#include <thread>

int main() {
  std::uint32_t word = 0;
  std::atomic_ref futex_word(word);
  std::atomic<bool> wake_finished = false;

  std::thread waker([&] {
    futex_word.store(1, std::memory_order_relaxed);
    syscall(SYS_futex, &word, FUTEX_WAKE_PRIVATE, 1);  // Nobody is waiting yet.
    wake_finished.store(true, std::memory_order_relaxed);
  });

  // Let the wake run first without a release/acquire handoff.
  while (!wake_finished.load(std::memory_order_relaxed))
    std::this_thread::yield();

  // Waiting for 0 must fail because the word is already 1.
  const long result = syscall(SYS_futex, &word, FUTEX_WAIT_PRIVATE, 0, nullptr);
  assert(result == -1 && errno == EAGAIN);
  assert(futex_word.load(std::memory_order_relaxed) == 1);

  waker.join();
}
