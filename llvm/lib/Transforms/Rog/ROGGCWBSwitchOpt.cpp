//===- ROGGCWBSwitchOpt.cpp - ROG GCWB switch opts -----------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "llvm/Transforms/Rog/ROGGCWBSwitchOpt.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/Statistic.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/ADT/StringSwitch.h"
#include "llvm/Analysis/AliasAnalysis.h"
#include "llvm/Analysis/Loads.h"
#include "llvm/Analysis/MemoryLocation.h"
#include "llvm/Analysis/ValueTracking.h"
#include "llvm/Demangle/Demangle.h"
#include "llvm/IR/CFG.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/GlobalAlias.h"
#include "llvm/IR/GlobalVariable.h"
#include "llvm/IR/InstrTypes.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/ROGGC.h"
#include "llvm/IR/Statepoint.h"
#include "llvm/IR/Value.h"
#include "llvm/Support/Casting.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/ErrorHandling.h"
#include <algorithm>

using namespace llvm;

#define DEBUG_TYPE "rog-gcwb-switch-opt"

STATISTIC(NumRedundantLoads,
          "Number of redundant ROG_GCWB_SWITCH loads removed");
STATISTIC(NumSunkColdLoads,
          "Number of write-barrier loads sunk into ROG_GCWB_SWITCH cold blocks");

static cl::opt<uint32_t> LoadBudget(
    "rog-gcwb-switch-opt-budget", cl::Hidden, cl::init(32),
    cl::desc("Instruction budget for reusing older ROG_GCWB_SWITCH loads "
             "inside the dataflow analysis (default = 32)"));

namespace {

static bool shouldOptimizeROGFunction(Function &F) {
  if (F.isDeclaration() || !F.hasGC() || F.getGC() != ROG_GC_NAME)
    return false;
  return !F.hasOptNone();
}

using BudgetTy = uint32_t;
using BudgetState = SmallVector<BudgetTy, 16>;

static bool isROGGCWBSwitchType(Type *Ty) {
  // CachePadded<AtomicBool> has a byte flag at offset zero followed by padding.
  auto *StorageTy = dyn_cast<StructType>(Ty);
  if (!StorageTy || StorageTy->getNumElements() != 2)
    return false;
  auto *PaddingTy = dyn_cast<ArrayType>(StorageTy->getElementType(1));
  if (!PaddingTy || !PaddingTy->getElementType()->isIntegerTy(8))
    return false;

  // Rust emits nested wrappers in declarations and [1 x i8] in definitions.
  Type *FlagTy = StorageTy->getElementType(0);
  while (auto *WrapperTy = dyn_cast<StructType>(FlagTy)) {
    if (WrapperTy->getNumElements() != 1)
      return false;
    FlagTy = WrapperTy->getElementType(0);
  }
  if (auto *BytesTy = dyn_cast<ArrayType>(FlagTy)) {
    if (BytesTy->getNumElements() != 1)
      return false;
    FlagTy = BytesTy->getElementType();
  }
  return FlagTy->isIntegerTy(8);
}

static Value *getSwitchGlobalObject(Value *Switch) {
  if (Switch == nullptr)
    return nullptr;

  Value *SwitchObject = Switch->stripPointerCastsAndAliases();
  auto *SwitchGlobal = dyn_cast<GlobalVariable>(SwitchObject);
  if (!SwitchGlobal)
    report_fatal_error("ROG_GCWB_SWITCH must resolve to a global variable",
                       /*gen_crash_diag=*/false);
  if (!isROGGCWBSwitchType(SwitchGlobal->getValueType()))
    report_fatal_error("ROG_GCWB_SWITCH must be CachePadded<AtomicBool>",
                       /*gen_crash_diag=*/false);
  return SwitchObject;
}

static Value *getROGGCWBSwitchObject(Module &M) {
  if (Value *SwitchObject =
          getSwitchGlobalObject(M.getNamedValue("ROG_GCWB_SWITCH")))
    return SwitchObject;
  return nullptr;
}

static bool isROGGCWBSwitchLoad(const LoadInst *LI, const Value *SwitchObject) {
  return LI->getType()->isIntegerTy(8) &&
         LI->getPointerOperand()->stripPointerCastsAndAliases() == SwitchObject;
}

static bool isIgnoredMarkerIntrinsic(const Instruction &I) {
  if (isa<DbgInfoIntrinsic>(I) || isa<PseudoProbeInst>(I) ||
      isa<LifetimeIntrinsic>(I))
    return true;
  if (const auto *II = dyn_cast<IntrinsicInst>(&I)) {
    switch (II->getIntrinsicID()) {
    case Intrinsic::assume:
    case Intrinsic::expect:
    case Intrinsic::expect_with_probability:
    case Intrinsic::experimental_noalias_scope_decl:
    case Intrinsic::invariant_start:
    case Intrinsic::invariant_end:
      return true;
    default:
      break;
    }
  }
  return false;
}

static bool isNonBlockingRustWbBufferMethod(StringRef Name) {
  // Strip ThinLTO promotion suffixes such as ".llvm.123456".
  StringRef BaseName = Name.split('.').first;
  if (!BaseName.starts_with("_R") || !BaseName.contains("WbBuffer"))
    return false;

  std::string Demangled =
      llvm::demangle(std::string_view(BaseName.data(), BaseName.size()));
  StringRef Rest(Demangled);
  constexpr StringRef WbBufferPrefix =
      "<rog_runtime::gc::wb_buffer::WbBuffer>::";
  if (!Rest.consume_front(WbBufferPrefix))
    return false;

  if (Rest == "bulk_pre_write_fair")
    return true;

  StringRef Method = Rest.split("::").first;
  StringRef Suffix = Rest.drop_front(Method.size());
  // Generic barrier methods demangle to "<...>::method::<T>" where the single
  // balanced generic argument list reaches the end of the symbol (rejecting
  // nested closures or inner helper functions).
  if (!Suffix.starts_with("::<") || !Suffix.ends_with('>'))
    return false;
  unsigned Depth = 0;
  for (size_t I = 2, E = Suffix.size(); I != E; ++I) {
    if (Suffix[I] == '<') {
      ++Depth;
    } else if (Suffix[I] == '>') {
      if (Depth == 0)
        return false;
      --Depth;
      if (Depth == 0 && I + 1 != E)
        return false;
    }
  }
  if (Depth != 0)
    return false;

  return StringSwitch<bool>(Method)
      .Cases(
          {
              "typed_bulk_pre_write",
              "typed_bulk_pre_write_fair",
              "typed_dst_bulk_write_barrier",
              "typed_src_bulk_write_barrier",
          },
          true)
      .Default(false);
}

static bool isNonBlockingCall(const Function *Callee) {
  if (Callee == nullptr)
    return false;

  StringRef Name = Callee->getName();
  bool Matched = StringSwitch<bool>(Name)
                     .Cases(
                         {
                             // write barrier
                             "pre_write_1",
                             "pre_write_2",
                             "bulk_pre_write",
                             // bulk write barrier
                             "dst_bulk_write_barrier",
                             "ptrmap_dst_bulk_write_barrier",
                             "src_bulk_write_barrier",
                             // non-inlined ABI wrappers
                             "rog_write_barrier_1",
                             "rog_write_barrier_2",
                             "rog_bulk_write_barrier",
                             "rog_dst_bulk_write_barrier",
                             "rog_ptrmap_dst_bulk_write_barrier",
                             "rog_src_bulk_write_barrier",
                         },
                         true)
                     .Default(false);
  if (Matched)
    return true;

  return isNonBlockingRustWbBufferMethod(Name);
}

static bool isBlockingCall(const Instruction &I) {
  auto *CB = dyn_cast<CallBase>(&I);
  if (!CB)
    return false;
  if (isIgnoredMarkerIntrinsic(*CB))
    return false;
  const Function *Callee = CB->getCalledFunction();
  // A statepoint preserves the blocking behavior of its wrapped callee.
  if (const auto *Statepoint = dyn_cast<GCStatepointInst>(CB))
    Callee = Statepoint->getActualCalledFunction();
  if (isNonBlockingCall(Callee))
    return false;
  // conservatively assume any call we don't recognize is a blocking call.
  return true;
}

static LoadInst *findRootReplacement(LoadInst *Load,
                                     DenseMap<LoadInst *, LoadInst *> &Repl) {
  SmallPtrSet<LoadInst *, 8> Seen;
  while (LoadInst *Next = Repl.lookup(Load)) {
    if (!Seen.insert(Load).second)
      break;
    Load = Next;
  }
  return Load;
}

static BudgetState getInitialBudgetState(unsigned NumLoads,
                                         BudgetTy Value = 0) {
  return BudgetState(NumLoads, Value);
}

static void clearBudgetState(BudgetState &State) {
  for (BudgetTy &Budget : State)
    Budget = 0;
}

static void decayBudgetState(BudgetState &State) {
  for (BudgetTy &Budget : State)
    if (Budget != 0)
      --Budget;
}

static void intersectBudgetState(BudgetState &State, const BudgetState &Other) {
  assert(State.size() == Other.size() && "state sizes must match");
  for (unsigned I = 0, E = State.size(); I != E; ++I)
    State[I] = std::min(State[I], Other[I]);
}

static void
transferInstruction(Instruction &I, BudgetState &State,
                    const DenseMap<LoadInst *, unsigned> &LoadToIndex) {
  // Marker/annotation intrinsics (debug info, pseudo probes, lifetime/expect
  // markers) emit no executing calls or safepoints.
  if (isIgnoredMarkerIntrinsic(I))
    return;

  if (isBlockingCall(I)) {
    clearBudgetState(State);
    return;
  }

  decayBudgetState(State);

  auto *LI = dyn_cast<LoadInst>(&I);
  if (LI == nullptr)
    return;

  auto It = LoadToIndex.find(LI);
  if (It != LoadToIndex.end())
    State[It->second] = LoadBudget;
}

static void transferBlock(BasicBlock &BB, BudgetState &State,
                          const DenseMap<LoadInst *, unsigned> &LoadToIndex) {
  for (Instruction &I : BB)
    transferInstruction(I, State, LoadToIndex);
}

static void computeAvailableLoadStates(
    Function &F, const DenseMap<LoadInst *, unsigned> &LoadToIndex,
    unsigned NumLoads, DenseMap<BasicBlock *, BudgetState> &In) {
  DenseMap<BasicBlock *, BudgetState> Out;
  BudgetState Zero = getInitialBudgetState(NumLoads, 0);
  BudgetState Top = getInitialBudgetState(NumLoads, LoadBudget);

  for (BasicBlock &BB : F) {
    In[&BB] = &BB == &F.getEntryBlock() ? Zero : Top;
    Out[&BB] = Top;
  }

  bool Changed = true;
  while (Changed) {
    Changed = false;

    for (BasicBlock &BB : F) {
      BudgetState NewIn = Zero;
      if (&BB != &F.getEntryBlock()) {
        bool SawPred = false;
        for (BasicBlock *Pred : predecessors(&BB)) {
          if (!SawPred) {
            NewIn = Out[Pred];
            SawPred = true;
          } else {
            intersectBudgetState(NewIn, Out[Pred]);
          }
        }
      }

      BudgetState NewOut = NewIn;
      transferBlock(BB, NewOut, LoadToIndex);

      if (NewIn != In[&BB]) {
        In[&BB] = NewIn;
        Changed = true;
      }
      if (NewOut != Out[&BB]) {
        Out[&BB] = NewOut;
        Changed = true;
      }
    }
  }
}

static LoadInst *findBestActiveReplacement(const BudgetState &State,
                                           ArrayRef<LoadInst *> Loads,
                                           unsigned CurrentIndex) {
  LoadInst *Best = nullptr;
  BudgetTy BestBudget = 0;

  for (unsigned I = 0, E = Loads.size(); I != E; ++I) {
    if (I == CurrentIndex || State[I] == 0)
      continue;

    if (Best == nullptr || BestBudget < State[I]) {
      Best = Loads[I];
      BestBudget = State[I];
    }
  }

  return Best;
}

static bool optimizeFunction(Function &F, const Value *SwitchObject) {
  SmallVector<LoadInst *, 16> Loads;
  DenseMap<LoadInst *, unsigned> LoadToIndex;
  for (BasicBlock &BB : F) {
    for (Instruction &I : BB)
      if (auto *LI = dyn_cast<LoadInst>(&I))
        if (isROGGCWBSwitchLoad(LI, SwitchObject)) {
          LoadToIndex[LI] = Loads.size();
          Loads.push_back(LI);
        }
  }

  if (Loads.size() < 2)
    return false;

  DenseMap<BasicBlock *, BudgetState> In;
  computeAvailableLoadStates(F, LoadToIndex, Loads.size(), In);

  DenseMap<LoadInst *, LoadInst *> Replacements;
  for (BasicBlock &BB : F) {
    BudgetState State = In[&BB];
    for (Instruction &I : BB) {
      auto *LI = dyn_cast<LoadInst>(&I);
      if (LI != nullptr) {
        auto It = LoadToIndex.find(LI);
        if (It != LoadToIndex.end()) {
          unsigned CurrentIndex = It->second;
          if (LoadInst *Replacement =
                  findBestActiveReplacement(State, Loads, CurrentIndex))
            Replacements[LI] = Replacement;
        }
      }

      transferInstruction(I, State, LoadToIndex);
    }
  }

  if (Replacements.empty())
    return false;

  for (auto &Entry : Replacements)
    Entry.second = findRootReplacement(Entry.second, Replacements);

  for (auto &Entry : Replacements) {
    LoadInst *Load = Entry.first;
    LoadInst *Replacement = Entry.second;
    Load->replaceAllUsesWith(Replacement);
  }

  for (LoadInst *Load : Loads) {
    if (!Replacements.contains(Load))
      continue;
    Load->eraseFromParent();
    ++NumRedundantLoads;
  }
  return true;
}

static std::pair<BasicBlock *, BasicBlock *>
getColdGCWBSwitchTarget(BasicBlock &BB, const Value *SwitchObject) {
  auto *BI = dyn_cast<BranchInst>(BB.getTerminator());
  if (!BI || !BI->isConditional())
    return {nullptr, nullptr};

  Value *Cond = BI->getCondition();
  bool ColdOnTrue = true;
  Value *Tested = nullptr;

  if (auto *ICmp = dyn_cast<ICmpInst>(Cond)) {
    auto *C = dyn_cast<ConstantInt>(ICmp->getOperand(1));
    if (!C || !C->isZero())
      return {nullptr, nullptr};
    if (ICmp->getPredicate() == ICmpInst::ICMP_NE) {
      ColdOnTrue = true;
      Tested = ICmp->getOperand(0);
    } else if (ICmp->getPredicate() == ICmpInst::ICMP_EQ) {
      ColdOnTrue = false;
      Tested = ICmp->getOperand(0);
    } else {
      return {nullptr, nullptr};
    }
  } else if (auto *Trunc = dyn_cast<TruncInst>(Cond)) {
    if (!Trunc->getType()->isIntegerTy(1))
      return {nullptr, nullptr};
    ColdOnTrue = true;
    Tested = Trunc->getOperand(0);
  } else {
    return {nullptr, nullptr};
  }

  if (auto *And = dyn_cast<BinaryOperator>(Tested)) {
    if (And->getOpcode() == Instruction::And) {
      if (auto *C = dyn_cast<ConstantInt>(And->getOperand(1)))
        if (C->isOne())
          Tested = And->getOperand(0);
    }
  }

  auto *SwLoad = dyn_cast<LoadInst>(Tested);
  if (!SwLoad || !isROGGCWBSwitchLoad(SwLoad, SwitchObject))
    return {nullptr, nullptr};

  BasicBlock *ColdBB = BI->getSuccessor(ColdOnTrue ? 0 : 1);
  BasicBlock *HotBB = BI->getSuccessor(ColdOnTrue ? 1 : 0);
  if (ColdBB == HotBB || ColdBB == &BB || ColdBB->isEHPad() ||
      ColdBB->getSinglePredecessor() != &BB)
    return {nullptr, nullptr};
  return {ColdBB, HotBB};
}

static bool allUsersInColdBlock(const Instruction &I,
                                const BasicBlock *ColdBB) {
  if (I.use_empty())
    return false;
  for (const User *U : I.users()) {
    const auto *UI = dyn_cast<Instruction>(U);
    if (!UI || isa<PHINode>(UI) || UI->getParent() != ColdBB)
      return false;
  }
  return true;
}

/// Return true if `HotBB` unconditionally reads or writes at least as many
/// bytes at `LI`'s exact pointer before any other memory access, side effect,
/// potentially-trapping instruction, or terminator. Used to preserve hardware
/// nil-deref SIGSEGV semantics under `null_pointer_is_valid`.
static bool hotBlockAccessesSameAddress(const BasicBlock *HotBB,
                                        const LoadInst *LI,
                                        const DataLayout &DL) {
  const Value *LoadPtr = LI->getPointerOperand()->stripPointerCasts();
  TypeSize LoadSize = DL.getTypeStoreSize(LI->getType());
  if (LoadSize.isScalable())
    return false;

  constexpr unsigned MaxSteps = 16;
  unsigned Steps = 0;
  for (const Instruction &I : *HotBB) {
    if (isa<PHINode>(I) || isa<DbgInfoIntrinsic>(I) || isa<PseudoProbeInst>(I))
      continue;
    if (++Steps > MaxSteps)
      return false;

    if (const auto *SI = dyn_cast<StoreInst>(&I)) {
      TypeSize StoreSize = DL.getTypeStoreSize(SI->getValueOperand()->getType());
      return !StoreSize.isScalable() &&
             StoreSize.getFixedValue() >= LoadSize.getFixedValue() &&
             SI->getPointerOperand()->stripPointerCasts() == LoadPtr;
    }

    if (const auto *HLI = dyn_cast<LoadInst>(&I)) {
      TypeSize HLoadSize = DL.getTypeStoreSize(HLI->getType());
      return !HLoadSize.isScalable() &&
             HLoadSize.getFixedValue() >= LoadSize.getFixedValue() &&
             HLI->getPointerOperand()->stripPointerCasts() == LoadPtr;
    }

    if (I.mayReadOrWriteMemory() || I.mayThrow() || I.isTerminator() ||
        !isSafeToSpeculativelyExecute(&I))
      return false;
  }

  return false;
}

/// Sink write-barrier operand loads (and their single-block freeze/cast/gep
/// chains) across `ROG_GCWB_SWITCH` checks into the cold barrier block.
///
/// `ROG_GCWB_SWITCH` is loaded with `seq_cst` ordering, which prevents generic
/// LLVM sinking passes from moving the pre-barrier old-value load across the
/// switch check. Because `ROG_GCWB_SWITCH` is only toggled during STW, reading
/// the slot inside the `ROG_GCWB_SWITCH != 0` branch (before the subsequent
/// store) is sound and eliminates an unconditional L1 load on every pointer
/// store while GC marking is inactive.
///
/// Under `null_pointer_is_valid` (Go functions using hardware SIGSEGV for
/// nil-deref panics), a load whose pointer is not proven dereferenceable is
/// only sunk if there are no intervening memory writes or trapping instructions
/// and `HotBB` unconditionally accesses the same address before any side
/// effect, preserving exact panic/defer-recover semantics.
static bool sinkColdWriteBarrierLoads(Function &F, const Value *SwitchObject,
                                      FunctionAnalysisManager &AM) {
  constexpr unsigned MaxClobbers = 32;
  const DataLayout &DL = F.getDataLayout();
  const bool NullPtrIsValid = F.nullPointerIsDefined();
  AAResults *AA = nullptr;
  bool Changed = false;

  for (BasicBlock &BB : F) {
    auto [ColdBB, HotBB] = getColdGCWBSwitchTarget(BB, SwitchObject);
    if (!ColdBB)
      continue;

    SmallVector<const Instruction *, 8> Clobbers;
    bool SawBarrier = false;
    bool SawTrappingNonMemInst = false;
    Instruction *Term = BB.getTerminator();

    for (auto It = Term->getIterator(); It != BB.begin();) {
      --It;
      Instruction &I = *It;

      if (isa<DbgInfoIntrinsic>(I) || isa<PseudoProbeInst>(I))
        continue;

      if (auto *LI = dyn_cast<LoadInst>(&I)) {
        if (isROGGCWBSwitchLoad(LI, SwitchObject))
          continue;

        if (!LI->isVolatile() && !LI->isAtomic() &&
            allUsersInColdBlock(I, ColdBB)) {
          bool CanSink = !SawBarrier;
          if (CanSink && NullPtrIsValid &&
              !isDereferenceablePointer(LI->getPointerOperand(), LI->getType(),
                                        DL, LI)) {
            CanSink = Clobbers.empty() && !SawTrappingNonMemInst &&
                      hotBlockAccessesSameAddress(HotBB, LI, DL);
          }
          if (CanSink && !Clobbers.empty()) {
            if (!AA)
              AA = &AM.getResult<AAManager>(F);
            MemoryLocation Loc = MemoryLocation::get(LI);
            for (const Instruction *C : Clobbers) {
              if (isModSet(AA->getModRefInfo(C, Loc))) {
                CanSink = false;
                break;
              }
            }
          }
          if (CanSink) {
            auto NextIt = std::next(It);
            I.moveBefore(ColdBB->getFirstInsertionPt());
            It = NextIt;
            ++NumSunkColdLoads;
            Changed = true;
            continue;
          }
        }

        if (LI->isAtomic() || LI->isVolatile())
          SawBarrier = true;
        continue;
      }

      if ((isa<FreezeInst>(I) || isa<CastInst>(I) ||
           isa<GetElementPtrInst>(I)) &&
          allUsersInColdBlock(I, ColdBB)) {
        auto NextIt = std::next(It);
        I.moveBefore(ColdBB->getFirstInsertionPt());
        It = NextIt;
        Changed = true;
        continue;
      }

      if (isa<CallBase>(I) || I.isFenceLike() || I.isVolatile() ||
          I.isAtomic()) {
        SawBarrier = true;
      } else if (I.mayWriteToMemory()) {
        if (Clobbers.size() >= MaxClobbers)
          SawBarrier = true;
        else
          Clobbers.push_back(&I);
      } else if (!isSafeToSpeculativelyExecute(&I)) {
        SawTrappingNonMemInst = true;
      }
    }
  }

  return Changed;
}

} // namespace

PreservedAnalyses ROGGCWBSwitchOptPass::run(Function &F,
                                            FunctionAnalysisManager &AM) {
  if (!shouldOptimizeROGFunction(F))
    return PreservedAnalyses::all();

  Value *SwitchObject = getROGGCWBSwitchObject(*F.getParent());
  if (SwitchObject == nullptr)
    return PreservedAnalyses::all();

  bool Changed = optimizeFunction(F, SwitchObject);
  Changed |= sinkColdWriteBarrierLoads(F, SwitchObject, AM);

  if (!Changed)
    return PreservedAnalyses::all();

  PreservedAnalyses PA;
  PA.preserveSet<CFGAnalyses>();
  return PA;
}
