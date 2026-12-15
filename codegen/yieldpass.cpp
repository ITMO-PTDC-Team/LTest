#include <atomic>
#include <set>
#include <string>

#include "../runtime/include/wmm_runtime.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/Analysis/AliasAnalysis.h"
#include "llvm/Analysis/CaptureTracking.h"
#include "llvm/Analysis/MemoryBuiltins.h"
#include "llvm/Analysis/MemoryLocation.h"
#include "llvm/Analysis/TargetLibraryInfo.h"
#include "llvm/Analysis/ValueTracking.h"
#include "llvm/Config/llvm-config.h"
#include "llvm/Demangle/Demangle.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/Module.h"
#include "llvm/Pass.h"
#include "llvm/Passes/PassBuilder.h"
#if LLVM_VERSION_MAJOR >= 22
#include "llvm/Plugins/PassPlugin.h"
#else
#include "llvm/Passes/PassPlugin.h"
#endif
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/PromoteMemToReg.h"
#include "mainreplacerpass.h"

using namespace llvm;
using ltest::wmm::AtomicRmwOp;

using Builder = IRBuilder<>;

using FunIndex = std::set<std::pair<StringRef, StringRef>>;

const StringRef nonatomic_attr = "ltest_nonatomic";
const StringRef atomic_attr = "ltest_atomic";

FunIndex CreateFunIndex(const Module &M) {
  FunIndex index{};
  for (auto it = M.global_begin(); it != M.global_end(); ++it) {
    if (it->getName() != "llvm.global.annotations") {
      continue;
    }
    auto *CA = dyn_cast<ConstantArray>(it->getOperand(0));
    for (auto o_it = CA->op_begin(); o_it != CA->op_end(); ++o_it) {
      auto *CS = dyn_cast<ConstantStruct>(o_it->get());
      auto *fun = dyn_cast<Function>(CS->getOperand(0));
      auto *AnnotationGL = dyn_cast<GlobalVariable>(CS->getOperand(1));
      auto annotation =
          dyn_cast<ConstantDataArray>(AnnotationGL->getInitializer())
              ->getAsCString();
      index.insert({annotation, fun->getName()});
    }
  }
  return index;
}

bool HasAttribute(const FunIndex &index, const StringRef name,
                  const StringRef attr) {
  return index.find({attr, name}) != index.end();
}

static bool HasAtomicOperationName(StringRef name) {
  return name.contains("atomic") &&
         (name.contains("load") || name.contains("store") ||
          name.contains("exchange") || name.contains("fetch_"));
}

struct YieldInserter {
  YieldInserter(Module &M, const std::set<const Instruction *> &skipped_accesses)
      : M(M), skipped_accesses(skipped_accesses) {
    CoroYieldF = M.getOrInsertFunction(
        "CoroYieldIfConcurrent",
        FunctionType::get(Type::getVoidTy(M.getContext()), {}));
  }

  void Run(const FunIndex &index) {
    for (auto &F : M) {
      if (IsAtomic(F.getName(), index)) {
        CollectAtomic(F, index);
      }
    }

    for (auto &F : M) {
      if (!F.isDeclaration() && F.getName() != "CoroYield" &&
          IsNonAtomic(F.getName(), index)) {
        InsertYields(F, index);
      }
    }
  }

 private:
  bool IsNonAtomic(const StringRef fun_name, const FunIndex &index) {
#if defined(LTEST_EXTERNAL_LAUNCH)
    //TODO can we choose here something wiser?
    return true;
#else
    return HasAttribute(index, fun_name, nonatomic_attr);
#endif
  }

  bool IsAtomic(const StringRef fun_name, const FunIndex &index) {
    return HasAttribute(index, fun_name, atomic_attr);
  }

  bool IsAtomicWrapperCall(Instruction *insn) {
    auto *call = dyn_cast<CallBase>(insn);
    if (call == nullptr) {
      return false;
    }

    auto *fun = call->getCalledFunction();
    if (fun == nullptr) {
      return false;
    }

    const auto name = fun->getName();
    return name.starts_with("__ltest_wmm_") || HasAtomicOperationName(name);
  }

  bool NeedInterrupt(Instruction *insn, const FunIndex &index) {
    if (skipped_accesses.contains(insn)) {
      return false;
    }
    if (isa<LoadInst>(insn) || isa<StoreInst>(insn) ||
        isa<AtomicRMWInst>(insn) || isa<AtomicCmpXchgInst>(insn) ||
        IsAtomicWrapperCall(insn) /*||
        isa<InvokeInst>(insn)*/) {
      return true;
    }
    return false;
  }

  void CollectAtomic(Function &F, const FunIndex &index) {
    auto name = F.getName();
    if (atomic.find(name) != atomic.end()) {
      return;
    }
    atomic.insert(name);
    for (auto &B : F) {
      for (auto &I : B) {
        if (auto call = dyn_cast<CallInst>(&I)) {
          auto fun = call->getCalledFunction();
          if (fun && !fun->isDeclaration()) {
            CollectAtomic(*fun, index);
          }
        }
        if (auto invoke = dyn_cast<InvokeInst>(&I)) {
          auto fun = invoke->getCalledFunction();
          if (fun && !fun->isDeclaration()) {
            CollectAtomic(*fun, index);
          }
        }
      }
    }
  }

  void InsertYields(Function &F, const FunIndex &index) {
    auto name = F.getName();
    if (F.isDeclaration() || visited.find(name) != visited.end() ||
        atomic.find(name) != atomic.end()) {
      return;
    }

    visited.insert(name);

    // Rust bitcode has already passed through LLVM optimization. Scheduling
    // can touch other threads' memory and allocate/free runtime state.
    constexpr Attribute::AttrKind invalidated[] = {
        Attribute::Memory,     Attribute::NoSync,       Attribute::NoFree,
        Attribute::NoCallback, Attribute::Speculatable, Attribute::WillReturn,
        Attribute::NoRecurse};
    for (auto attr : invalidated) F.removeFnAttr(attr);
    for (auto &B : F) {
      for (auto &I : B) {
        if (auto *call = dyn_cast<CallBase>(&I);
            call && !isa<IntrinsicInst>(call)) {
          for (auto attr : invalidated) call->removeFnAttr(attr);
        }
      }
    }

    Builder Builder(&*F.begin());
    for (auto &B : F) {
      for (auto it = B.begin(); std::next(it) != B.end(); ++it) {
        // !ItsYieldInst(&*std::next(it)) - after each load, store, atomicrmw
        // instruction, but not in a row
        if (NeedInterrupt(&*it, index) && !ItsYieldInst(&*std::next(it))) {
          Builder.SetInsertPoint(&*std::next(it));
          Builder.CreateCall(CoroYieldF, {})->getIterator();
          ++it;
        }
      }
    }

// This change was added to instrument methods recusively for some VK data
// structure, which had a lot of methods inside of it. This change allows to
// insert thread interleavings in the methods without marking them with
// `non_atomic` attribute. This flag is unset by default, because it might cause
// wmm tests to instrument the LTest code, which is leads to errors.
#if defined(LTEST_RECURSIVE_YIELDS)
    for (auto &B : F) {
      for (auto &I : B) {
        if (auto call = dyn_cast<CallInst>(&I)) {
          auto fun = call->getCalledFunction();
          if (fun && !fun->isDeclaration()) {
            InsertYields(*fun, index);
          }
        }
        if (auto invoke = dyn_cast<InvokeInst>(&I)) {
          auto fun = invoke->getCalledFunction();
          if (fun && !fun->isDeclaration()) {
            InsertYields(*fun, index);
          }
        }
      }
    }
#endif

  }

  bool ItsYieldInst(Instruction *inst) {
    if (auto call = dyn_cast<CallInst>(inst)) {
      if (auto fun = call->getCalledFunction()) {
        if (fun->hasName() &&
            (fun->getName() == "CoroYield" ||
             fun->getName() == CoroYieldF.getCallee()->getName())) {
          return true;
        }
      }
    }
    return false;
  }

  Module &M;
  FunctionCallee CoroYieldF;
  std::set<StringRef> visited{};
  std::set<StringRef> atomic{};
  const std::set<const Instruction *> &skipped_accesses;
};

static int StdOrderFromLlvm(AtomicOrdering ordering) {
  switch (ordering) {
    case AtomicOrdering::Monotonic:
      return static_cast<int>(std::memory_order_relaxed);
    case AtomicOrdering::Acquire:
      return static_cast<int>(std::memory_order_acquire);
    case AtomicOrdering::Release:
      return static_cast<int>(std::memory_order_release);
    case AtomicOrdering::AcquireRelease:
      return static_cast<int>(std::memory_order_acq_rel);
    case AtomicOrdering::SequentiallyConsistent:
      return static_cast<int>(std::memory_order_seq_cst);
    case AtomicOrdering::NotAtomic:
      return ltest::wmm::kPlainAccess;
    case AtomicOrdering::Unordered:
    default:
      return static_cast<int>(std::memory_order_relaxed);
  }
}

static std::string TypeSuffix(Type *ty, const Module &M) {
  if (auto *ptr_ty = dyn_cast<PointerType>(ty)) {
    const auto &layout = M.getDataLayout();
    if (layout.isNonIntegralPointerType(ptr_ty)) {
      return "";
    }
    // Use the same hook whether Clang represents the pointer as ptr or bits.
    ty = layout.getIntPtrType(ptr_ty);
  }
  if (!ty->isIntegerTy()) {
    return "";
  }
  unsigned bits = ty->getIntegerBitWidth();
  switch (bits) {
    case 1:  // LLVM i1 values occupy a byte in memory.
    case 8:
      return "i8";
    case 16:
      return "i16";
    case 32:
      return "i32";
    case 64:
      return "i64";
    default:
      return "";
  }
}

static bool IsSupportedType(Type *ty, const Module &M) {
  return !TypeSuffix(ty, M).empty();
}

static Value *ToRuntimeValue(Builder &B, Value *value) {
  if (value->getType()->isPointerTy()) {
    return B.CreatePtrToInt(value, B.getInt64Ty());
  }
  return B.CreateZExt(value, B.getInt64Ty());
}

static Value *FromRuntimeValue(Builder &B, Value *value, Type *ty) {
  if (ty->isPointerTy()) {
    return B.CreateIntToPtr(value, ty);
  }
  return B.CreateTrunc(value, ty);
}

// Pass value bits and flags as i64 to avoid target-specific extension attributes.
// Zero-extend inputs and truncate results to the original LLVM type.
static FunctionCallee GetLoadCallee(Module &M, Type *val_ty) {
  auto &ctx = M.getContext();
  return M.getOrInsertFunction("__ltest_wmm_load_" + TypeSuffix(val_ty, M),
                               Type::getInt64Ty(ctx), PointerType::get(ctx, 0),
                               Type::getInt32Ty(ctx));
}

static FunctionCallee GetStoreCallee(Module &M, Type *val_ty) {
  auto &ctx = M.getContext();
  return M.getOrInsertFunction("__ltest_wmm_store_" + TypeSuffix(val_ty, M),
                               Type::getVoidTy(ctx), PointerType::get(ctx, 0),
                               Type::getInt32Ty(ctx), Type::getInt64Ty(ctx));
}

static Value *CreateCmpXchgCall(IRBuilder<> &B, Module &M, Value *addr,
                               Value *expected, Value *desired,
                               Value *success_order, Value *failure_order,
                               bool is_weak) {
  auto name = "__ltest_wmm_cmpxchg_" + TypeSuffix(desired->getType(), M);
  auto *ptr = B.getPtrTy();
  auto *i32 = B.getInt32Ty();
  auto *i64 = B.getInt64Ty();
  auto callee = M.getOrInsertFunction(name, i64, ptr, ptr, i64, i32, i32, i64);
  auto *result = B.CreateCall(
      callee, {addr, expected, ToRuntimeValue(B, desired), success_order,
               failure_order, B.getInt64(is_weak)});
  return B.CreateTrunc(result, B.getInt1Ty());
}

static Value *ToVoidPtr(IRBuilder<> &B, Value *ptr) {
  auto *i8ptr = PointerType::get(B.getContext(), 0);
  if (ptr->getType() == i8ptr) {
    return ptr;
  }
  return B.CreateBitCast(ptr, i8ptr);
}

static bool IsAtomicWrapper(const CallBase &call) {
  const auto *callee = call.getCalledFunction();
  if (!callee || callee->isDeclaration()) {
    return false;
  }
  const auto name = callee->getName();
  if (name.contains("__atomic")) {
    return true;
  }
  if (!HasAtomicOperationName(name)) {
    return false;
  }
  const auto demangled = demangle(name);
  return StringRef(demangled).split('(').first.contains("std::");
}

static void InlineAtomicWrapper(CallBase &call,
                                SmallPtrSetImpl<const Function *> &active) {
  const auto *callee = call.getCalledFunction();
  if (!active.insert(callee).second) {
    return;
  }

  InlineFunctionInfo info;
  if (InlineFunction(call, info).isSuccess()) {
    for (auto *nested : info.InlinedCallSites) {
      if (IsAtomicWrapper(*nested)) {
        InlineAtomicWrapper(*nested, active);
      }
    }
  }
  active.erase(callee);
}

struct WmmAtomicInserter {
  explicit WmmAtomicInserter(Module &M) : M(M) {}

  void InlineWrappers() {
    for (auto &F : M) {
      if (!F.isDeclaration()) {
        InlineAtomicWrappers(F);
      }
    }
  }

  void Run() {
    for (auto &F : M) {
      if (!F.isDeclaration()) {
        InstrumentFunction(F);
      }
    }
  }

 private:
  void InlineAtomicWrappers(Function &F) {
    // Inlining can split blocks and expose new atomic instructions.
    SmallVector<CallBase *, 8> wrappers;
    for (auto &I : instructions(F)) {
      if (auto *call = dyn_cast<CallBase>(&I);
          call && IsAtomicWrapper(*call)) {
        wrappers.push_back(call);
      }
    }
    SmallPtrSet<const Function *, 4> active;
    for (auto *call : wrappers) {
      InlineAtomicWrapper(*call, active);
    }
  }

  void InstrumentFunction(Function &F) {
    for (auto &I : make_early_inc_range(instructions(F))) {
      if (auto *LI = dyn_cast<LoadInst>(&I)) {
        InstrumentLoad(LI);
      } else if (auto *SI = dyn_cast<StoreInst>(&I)) {
        InstrumentStore(SI);
      } else if (auto *CX = dyn_cast<AtomicCmpXchgInst>(&I)) {
        InstrumentCmpXchg(CX);
      } else if (auto *RMW = dyn_cast<AtomicRMWInst>(&I)) {
        InstrumentRmw(RMW);
      }
    }
  }

  void InstrumentLoad(LoadInst *LI) {
    auto *val_ty = LI->getType();
    if (!IsSupportedType(val_ty, M) || LI->getPointerAddressSpace() != 0 ||
        (!LI->isAtomic() && LI->isVolatile())) {
      return;
    }

    IRBuilder<> B(LI);
    auto *order = B.getInt32(StdOrderFromLlvm(LI->getOrdering()));
    ReplaceLoad(B, LI, LI->getPointerOperand(), order);
    LI->eraseFromParent();
  }

  void InstrumentStore(StoreInst *SI) {
    auto *val_ty = SI->getValueOperand()->getType();
    if (!IsSupportedType(val_ty, M) || SI->getPointerAddressSpace() != 0 ||
        (!SI->isAtomic() && SI->isVolatile())) {
      return;
    }

    IRBuilder<> B(SI);
    auto *order = B.getInt32(StdOrderFromLlvm(SI->getOrdering()));
    CreateStore(B, SI->getPointerOperand(), order, SI->getValueOperand());
    SI->eraseFromParent();
  }

  void InstrumentCmpXchg(AtomicCmpXchgInst *CX) {
    auto *val_ty = CX->getCompareOperand()->getType();
    if (!IsSupportedType(val_ty, M)) {
      return;
    }

    // A single scratch slot also covers cmpxchg inside a loop.
    IRBuilder<> entry(
        &*CX->getFunction()->getEntryBlock().getFirstInsertionPt());
    auto *expected = entry.CreateAlloca(val_ty);

    IRBuilder<> B(CX);
    auto *order_success = B.getInt32(StdOrderFromLlvm(CX->getSuccessOrdering()));
    auto *order_failure = B.getInt32(StdOrderFromLlvm(CX->getFailureOrdering()));
    auto *addr = ToVoidPtr(B, CX->getPointerOperand());
    B.CreateStore(CX->getCompareOperand(), expected);

    auto *success = CreateCmpXchgCall(
        B, M, addr, expected, CX->getNewValOperand(), order_success,
        order_failure, CX->isWeak());

    auto *old = B.CreateLoad(val_ty, expected);
    auto *result =
        B.CreateInsertValue(PoisonValue::get(CX->getType()), old, {0});
    CX->replaceAllUsesWith(B.CreateInsertValue(result, success, {1}));
    CX->eraseFromParent();
  }

  void InstrumentRmw(AtomicRMWInst *RMW) {
    auto *val_ty = RMW->getType();
    if (!IsSupportedType(val_ty, M) || val_ty->isIntegerTy(1)) {
      return;
    }

    AtomicRmwOp op;
    switch (RMW->getOperation()) {
      case AtomicRMWInst::Xchg:
        op = AtomicRmwOp::Exchange;
        break;
      case AtomicRMWInst::Add:
        op = AtomicRmwOp::FetchAdd;
        break;
      case AtomicRMWInst::Sub:
        op = AtomicRmwOp::FetchSub;
        break;
      case AtomicRMWInst::And:
        op = AtomicRmwOp::FetchAnd;
        break;
      case AtomicRMWInst::Or:
        op = AtomicRmwOp::FetchOr;
        break;
      case AtomicRMWInst::Xor:
        op = AtomicRmwOp::FetchXor;
        break;
      case AtomicRMWInst::Max:
        op = AtomicRmwOp::FetchMax;
        break;
      case AtomicRMWInst::Min:
        op = AtomicRmwOp::FetchMin;
        break;
      case AtomicRMWInst::UMax:
        op = AtomicRmwOp::FetchUMax;
        break;
      case AtomicRMWInst::UMin:
        op = AtomicRmwOp::FetchUMin;
        break;
      default:
        return;
    }

    IRBuilder<> B(RMW);
    auto *addr = ToVoidPtr(B, RMW->getPointerOperand());
    auto *order = B.getInt32(StdOrderFromLlvm(RMW->getOrdering()));
    auto *i64 = B.getInt64Ty();
    auto callee =
        M.getOrInsertFunction("__ltest_wmm_rmw_" + TypeSuffix(val_ty, M), i64,
                              B.getPtrTy(), B.getInt32Ty(), B.getInt32Ty(), i64);
    auto *operand = ToRuntimeValue(B, RMW->getValOperand());
    auto *call = B.CreateCall(
        callee, {addr, order, B.getInt32(static_cast<int>(op)), operand});
    RMW->replaceAllUsesWith(FromRuntimeValue(B, call, val_ty));
    RMW->eraseFromParent();
  }

  void ReplaceLoad(IRBuilder<> &B, Instruction *I, Value *addr, Value *order) {
    auto *ty = I->getType();
    auto *call =
        B.CreateCall(GetLoadCallee(M, ty), {ToVoidPtr(B, addr), order});
    I->replaceAllUsesWith(FromRuntimeValue(B, call, ty));
  }

  void CreateStore(IRBuilder<> &B, Value *addr, Value *order, Value *value) {
    B.CreateCall(GetStoreCallee(M, value->getType()),
                 {ToVoidPtr(B, addr), order, ToRuntimeValue(B, value)});
  }

  Module &M;
};

namespace {

struct YieldInsertPass final : public PassInfoMixin<YieldInsertPass> {
  PreservedAnalyses run(Module &M, ModuleAnalysisManager &AM) {
    auto fun_index = CreateFunIndex(M);

    WmmAtomicInserter wmm{M};
    wmm.InlineWrappers();
    AM.invalidate(M, PreservedAnalyses::none());

    // Classify before adding calls, while the analyses still describe the IR.
    auto &FAM = AM.getResult<FunctionAnalysisManagerModuleProxy>(M).getManager();
    std::set<const Instruction *> skipped_accesses;
    for (auto &F : M) {
      if (F.isDeclaration()) {
        continue;
      }
      auto &AA = FAM.getResult<AAManager>(F);
      SmallDenseMap<const Value *, bool, 8> captured;
      for (auto &B : F) {
        for (auto &I : B) {
          auto *load = dyn_cast<LoadInst>(&I);
          auto *store = dyn_cast<StoreInst>(&I);
          if ((!load && !store) || (load && !load->isSimple()) ||
              (store && !store->isSimple())) {
            continue;
          }
          auto *pointer = load ? load->getPointerOperand()
                               : store->getPointerOperand();
          auto *object = getUnderlyingObject(pointer);
          // A noalias argument alone does not establish thread-private storage.
#if LLVM_VERSION_MAJOR >= 22
          bool private_stack = false;
          if (isa<AllocaInst>(object)) {
            auto [entry, inserted] = captured.try_emplace(object, false);
            if (inserted) {
              entry->second =
                  PointerMayBeCaptured(object, /*ReturnCaptures=*/false);
            }
            private_stack = !entry->second;
          }
#else
          const bool private_stack =
              isa<AllocaInst>(object) && isNonEscapingLocalObject(object, &captured);
#endif
          if (private_stack ||
              (load && AA.pointsToConstantMemory(MemoryLocation::get(load),
                                                false))) {
            skipped_accesses.insert(&I);
          }
        }
      }
    }

    YieldInserter gen{M, skipped_accesses};
    gen.Run(fun_index);
    wmm.Run();
    return PreservedAnalyses::none();
  };
};

struct WmmStoragePass final : public PassInfoMixin<WmmStoragePass> {
  static bool isRequired() { return true; }

  PreservedAnalyses run(Function &F, FunctionAnalysisManager &AM) {
    auto &M = *F.getParent();
    auto *ptr_ty = PointerType::getUnqual(M.getContext());
    const auto &TLI = AM.getResult<TargetLibraryAnalysis>(F);
    ObjectSizeOffsetEvaluator sizes(M.getDataLayout(), &TLI, M.getContext());
    SmallVector<AllocaInst *, 8> stack_slots;
    SmallPtrSet<const Value *, 8> with_lifetime;
    SmallVector<Instruction *, 16> starts;
    constexpr unsigned lifetime_address_index = LLVM_VERSION_MAJOR >= 22 ? 0 : 1;

    for (auto &I : instructions(F)) {
      if (auto *slot = dyn_cast<AllocaInst>(&I);
          slot && slot->getType() == ptr_ty && !isAllocaPromotable(slot)) {
        stack_slots.push_back(slot);
      } else if (auto *marker = dyn_cast<IntrinsicInst>(&I);
                 marker && marker->getIntrinsicID() == Intrinsic::lifetime_start) {
        auto *addr = marker->getArgOperand(lifetime_address_index);
        auto *slot = dyn_cast<AllocaInst>(getUnderlyingObject(addr));
        if (addr->getType() == ptr_ty && slot && !isAllocaPromotable(slot)) {
          with_lifetime.insert(slot);
          starts.push_back(marker);
        }
      }
    }

    for (auto *slot : stack_slots) {
      if (!with_lifetime.contains(slot)) {
        starts.push_back(slot);
      }
    }
    for (auto *start : starts) {
      IRBuilder<> B(start->getNextNode());
      Value *addr = start;
      Value *size = nullptr;
      if (auto *marker = dyn_cast<IntrinsicInst>(start)) {
        addr = marker->getArgOperand(lifetime_address_index);
        if constexpr (lifetime_address_index == 1) {
          auto *marker_size = cast<ConstantInt>(marker->getArgOperand(0));
          if (!marker_size->isMinusOne()) {
            size = marker_size;
          }
        }
      }
      if (!size) {
        size = sizes.compute(addr).Size;
      }
      if (size) {
        auto hook = M.getOrInsertFunction("__ltest_begin_storage_lifetime",
                                          B.getVoidTy(), ptr_ty, B.getInt64Ty());
        B.CreateCall(hook, {addr, B.CreateZExtOrTrunc(size, B.getInt64Ty())});
      }
    }

    return PreservedAnalyses::none();
  }
};

}  // namespace

extern "C" LLVM_ATTRIBUTE_WEAK ::llvm::PassPluginLibraryInfo
llvmGetPassPluginInfo() {
  return {.APIVersion = LLVM_PLUGIN_API_VERSION,
          .PluginName = "yield_insert",
          .PluginVersion = "v0.1",
          .RegisterPassBuilderCallbacks = [](PassBuilder &PB) {
            // This parsing we need for testing with opt
            PB.registerPipelineParsingCallback(
                [](StringRef Name, ModulePassManager &mpm,
                   ArrayRef<PassBuilder::PipelineElement>) {
                  if (Name == "ltest-yield") {
                    mpm.addPass(YieldInsertPass());
                    return true;
                  }
                  if (Name == "mainreplacer") {
                    mpm.addPass(MainReplacerPass());
                    return true;
                  }
                  return false;
                });
#if defined(LTEST_EXTERNAL_LAUNCH)
            PB.registerPipelineStartEPCallback(
                [](ModulePassManager &MPM, OptimizationLevel) {
                  MPM.addPass(MainReplacerPass());
                });
#endif
            PB.registerOptimizerLastEPCallback(
                [](ModulePassManager &MPM, OptimizationLevel, auto...) {
                  MPM.addPass(YieldInsertPass());
                  MPM.addPass(createModuleToFunctionPassAdaptor(WmmStoragePass()));
                });
          }};
}
