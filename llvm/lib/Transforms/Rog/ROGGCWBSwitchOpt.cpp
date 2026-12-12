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
#include "llvm/Analysis/MemoryLocation.h"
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

static bool isNonBlockingCall(const Function *Callee) {
  if (Callee == nullptr)
    return false;

  return StringSwitch<bool>(Callee->getName())
      .Cases(
          {
              // write barrier
              "pre_write_1",
              "pre_write_2",
              "bulk_pre_write",
              // bulk write barrier
              "dst_bulk_write_barrier",
              "src_bulk_write_barrier",
          },
          true)
      .Default(false);
}

static bool isBlockingCall(const Instruction &I) {
  auto *CB = dyn_cast<CallBase>(&I);
  if (!CB)
    return false;
  if (isa<DbgInfoIntrinsic>(CB))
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
  // Pseudo probes are profiling markers, not executing calls or safepoints.
  if (isa<DbgInfoIntrinsic>(I) || isa<PseudoProbeInst>(I))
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

static BasicBlock *getColdGCWBSwitchTarget(BasicBlock &BB,
                                           const Value *SwitchObject) {
  auto *BI = dyn_cast<BranchInst>(BB.getTerminator());
  if (!BI || !BI->isConditional())
    return nullptr;

  Value *Cond = BI->getCondition();
  bool ColdOnTrue = true;
  Value *Tested = nullptr;

  if (auto *ICmp = dyn_cast<ICmpInst>(Cond)) {
    auto *C = dyn_cast<ConstantInt>(ICmp->getOperand(1));
    if (!C || !C->isZero())
      return nullptr;
    if (ICmp->getPredicate() == ICmpInst::ICMP_NE) {
      ColdOnTrue = true;
      Tested = ICmp->getOperand(0);
    } else if (ICmp->getPredicate() == ICmpInst::ICMP_EQ) {
      ColdOnTrue = false;
      Tested = ICmp->getOperand(0);
    } else {
      return nullptr;
    }
  } else if (auto *Trunc = dyn_cast<TruncInst>(Cond)) {
    if (!Trunc->getType()->isIntegerTy(1))
      return nullptr;
    ColdOnTrue = true;
    Tested = Trunc->getOperand(0);
  } else {
    return nullptr;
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
    return nullptr;

  BasicBlock *ColdBB = BI->getSuccessor(ColdOnTrue ? 0 : 1);
  if (ColdBB == &BB || ColdBB->isEHPad() ||
      ColdBB->getSinglePredecessor() != &BB)
    return nullptr;
  return ColdBB;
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

/// Sink write-barrier operand loads (and their single-block freeze/cast/gep
/// chains) across `ROG_GCWB_SWITCH` checks into the cold barrier block.
///
/// `ROG_GCWB_SWITCH` is loaded with `seq_cst` ordering, which prevents generic
/// LLVM sinking passes from moving the pre-barrier old-value load across the
/// switch check. Because `ROG_GCWB_SWITCH` is only toggled during STW, reading
/// the slot inside the `ROG_GCWB_SWITCH != 0` branch (before the subsequent
/// store) is sound and eliminates an unconditional L1 load on every pointer
/// store while GC marking is inactive.
static bool sinkColdWriteBarrierLoads(Function &F, const Value *SwitchObject,
                                      AAResults &AA) {
  constexpr unsigned MaxClobbers = 32;
  bool Changed = false;

  for (BasicBlock &BB : F) {
    BasicBlock *ColdBB = getColdGCWBSwitchTarget(BB, SwitchObject);
    if (!ColdBB)
      continue;

    SmallVector<const Instruction *, 8> Clobbers;
    bool SawBarrier = false;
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
          bool Clobbered = SawBarrier;
          if (!Clobbered) {
            MemoryLocation Loc = MemoryLocation::get(LI);
            for (const Instruction *C : Clobbers) {
              if (isModSet(AA.getModRefInfo(C, Loc))) {
                Clobbered = true;
                break;
              }
            }
          }
          if (!Clobbered) {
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

      if (isa<CallBase>(I) || I.isFenceLike() || isa<AtomicRMWInst>(I) ||
          isa<AtomicCmpXchgInst>(I)) {
        SawBarrier = true;
      } else if (I.mayWriteToMemory()) {
        if (Clobbers.size() >= MaxClobbers)
          SawBarrier = true;
        else
          Clobbers.push_back(&I);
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
  AAResults &AA = AM.getResult<AAManager>(F);
  Changed |= sinkColdWriteBarrierLoads(F, SwitchObject, AA);

  if (!Changed)
    return PreservedAnalyses::all();

  PreservedAnalyses PA;
  PA.preserveSet<CFGAnalyses>();
  return PA;
}
