#pragma once

#include <cstddef>
#include <functional>

namespace ltest {

class DonorTls;

void* CurrentTlsBase() noexcept;

// Start the donor in the forked worker without waiting for it to park.
void StartLogicalThreadTls(std::size_t thread);
// Wait for the donor to park before exposing its TLS or debugger record.
// Donor storage lives until child _exit.
DonorTls& GetLogicalThreadTls(std::size_t thread);
void RunWithLogicalThreadTls(std::size_t thread,
                             const std::function<void()>& function);

}  // namespace ltest
