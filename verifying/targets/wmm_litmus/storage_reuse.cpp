#include "storage_reuse.h"

// Keep initialization outside the LLVM pass so stale graph values are visible.
void Initialize(int& value, int initial) { value = initial; }

Cell* MakeCell(int initial) { return new Cell{1, initial}; }

void DeleteCell(Cell* cell) { delete cell; }
