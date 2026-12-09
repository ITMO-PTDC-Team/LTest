#include <linux/futex.h>
#include <sys/syscall.h>
#include <unistd.h>

#include <atomic>
#include <cassert>
#include <cerrno>
#include <cstdint>

int main() {
  std::uint32_t word = 0;
  std::atomic_ref(word).store(1, std::memory_order_relaxed);

  const long result =
      syscall(SYS_futex, &word, FUTEX_WAIT_PRIVATE, 0, nullptr, nullptr, 0);
  assert(result == -1 && errno == EAGAIN);
}
