#include <dlfcn.h>

#include <cerrno>
#include <cstdlib>

#include "runtime/include/wmm_runtime.h"

// dlsym can allocate while resolving the interposed allocator symbols.
extern "C" void* __libc_malloc(std::size_t) noexcept;
extern "C" void* __libc_calloc(std::size_t, std::size_t) noexcept;
extern "C" void* __libc_realloc(void*, std::size_t) noexcept;
extern "C" void* __libc_memalign(std::size_t, std::size_t) noexcept;
extern "C" void __libc_free(void*) noexcept;

namespace {

int BootstrapPosixMemalign(void** addr, std::size_t alignment,
                           std::size_t size) noexcept {
  if (alignment < sizeof(void*) || (alignment & (alignment - 1)) != 0) {
    return EINVAL;
  }
  const int saved_errno = errno;
  void* result = __libc_memalign(alignment, size);
  const int status = result ? 0 : errno;
  errno = saved_errno;
  if (result) *addr = result;
  return status;
}

struct Allocator {
  decltype(&::malloc) malloc;
  decltype(&::calloc) calloc;
  decltype(&::realloc) realloc;
  decltype(&::free) free;
  decltype(&::aligned_alloc) aligned_alloc;
  decltype(&::posix_memalign) posix_memalign;
};

constexpr Allocator bootstrap{__libc_malloc, __libc_calloc, __libc_realloc,
                              __libc_free, __libc_memalign,
                              BootstrapPosixMemalign};
constinit const Allocator* allocator = &bootstrap;

template <typename Function>
Function ResolveAllocator(const char* name, Function fallback) {
  auto function = reinterpret_cast<Function>(dlsym(RTLD_NEXT, name));
  return function ? function : fallback;
}

[[gnu::constructor]] void InitAllocator() {
  const int saved_errno = errno;
  // Keep using glibc until all the allocator entry points have been resolved.
  static const Allocator native{
      ResolveAllocator("malloc", bootstrap.malloc),
      ResolveAllocator("calloc", bootstrap.calloc),
      ResolveAllocator("realloc", bootstrap.realloc),
      ResolveAllocator("free", bootstrap.free),
      ResolveAllocator("aligned_alloc", bootstrap.aligned_alloc),
      ResolveAllocator("posix_memalign", bootstrap.posix_memalign),
  };
  allocator = &native;
  errno = saved_errno;
}

void* TrackAllocation(void* addr, std::size_t size, void* previous = nullptr) {
  if (addr && allocator != &bootstrap) {
    const int saved_errno = errno;
    __ltest_heap_allocation(addr, size, previous);
    errno = saved_errno;
  }
  return addr;
}

void TrackFree(void* addr) {
  if (addr && allocator != &bootstrap) {
    const int saved_errno = errno;
    __ltest_heap_free(addr);
    errno = saved_errno;
  }
}

}  // namespace

extern "C" void* malloc(std::size_t size) noexcept {
  auto* addr = allocator->malloc(size);
  return TrackAllocation(addr, size);
}

extern "C" void* calloc(std::size_t count, std::size_t size) noexcept {
  auto* addr = allocator->calloc(count, size);
  return TrackAllocation(addr, count * size);
}

extern "C" void* realloc(void* addr, std::size_t size) noexcept {
  const auto previous = reinterpret_cast<uintptr_t>(addr);
  auto* result = allocator->realloc(addr, size);
  if (!result && size == 0) {
    // glibc frees a non-null input to realloc(p, 0).
    TrackFree(reinterpret_cast<void*>(previous));
  }
  return TrackAllocation(result, size, reinterpret_cast<void*>(previous));
}

extern "C" void free(void* addr) noexcept {
  TrackFree(addr);
  allocator->free(addr);
}

extern "C" void* aligned_alloc(std::size_t alignment,
                               std::size_t size) noexcept {
  auto* addr = allocator->aligned_alloc(alignment, size);
  return TrackAllocation(addr, size);
}

extern "C" int posix_memalign(void** addr, std::size_t alignment,
                               std::size_t size) noexcept {
  const int status = allocator->posix_memalign(addr, alignment, size);
  if (status == 0) TrackAllocation(*addr, size);
  return status;
}
