#pragma once

#include <atomic>
#include <cstdint>

struct Cell {
  std::uint64_t id;
  alignas(std::atomic_ref<int>::required_alignment) int value;
};

void Initialize(int& value, int initial);
Cell* MakeCell(int initial);
void DeleteCell(Cell* cell);
