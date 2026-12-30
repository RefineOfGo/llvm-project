//===- X86ExpandROGStackCheck.cpp - Expand ROG entry checks ---------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "X86.h"
#include "X86InstrBuilder.h"
#include "X86InstrInfo.h"
#include "X86MachineFunctionInfo.h"
#include "X86Subtarget.h"
#include "llvm/CodeGen/CFIInstBuilder.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/ROGStackCheck.h"
#include "llvm/Target/ROGRuntimeSymbols.h"
#include "llvm/Target/TargetMachine.h"

using namespace llvm;

static bool expandROGStackCheck(MachineFunction &MF) {
  auto Blocks = ROGStackCheck::split(MF, X86::ROG_STACK_CHECK);
  if (!Blocks)
    return false;

  auto &[Check, Body, Grow, Size] = *Blocks;
  const auto &ST = MF.getSubtarget<X86Subtarget>();
  const auto &TII = *ST.getInstrInfo();
  const DebugLoc DL;
  if (!isInt<32>(Size))
    report_fatal_error("ROG stack frame exceeds x86 displacement range");

  const bool Linux = ST.getTargetTriple().isOSLinux();
  if (!Linux && !ST.getTargetTriple().isOSDarwin())
    report_fatal_error("ROG stack checks require Linux or Darwin");

  const bool LargeFrame = Size >= kROGStackRedZoneSize;
  if (LargeFrame) {
    addRegOffset(BuildMI(&Check, DL, TII.get(X86::LEA64r), X86::R11),
                 X86::RSP, false, -int64_t(Size));
    Grow.addLiveIn(X86::R11);
  }
  Grow.addLiveIn(X86::RBP);
  Grow.sortUniqueLiveIns();
  BuildMI(&Check, DL, TII.get(X86::CMP64rm))
      .addReg(LargeFrame ? X86::R11 : X86::RSP)
      .addReg(0)
      .addImm(1)
      .addReg(0)
      .addImm(Linux ? -16 : 0x30)
      .addReg(Linux ? X86::FS : X86::GS);
  BuildMI(&Check, DL, TII.get(X86::JCC_1))
      .addMBB(&Grow)
      .addImm(X86::COND_BE);

  // RBP carries the required SP across both direct and indirect calls.
  // The wrapper reconstructs this frame link from its own incoming RSP.
  BuildMI(&Grow, DL, TII.get(X86::PUSH64r)).addReg(X86::RBP);
  if (MF.needsFrameMoves()) {
    CFIInstBuilder CFI(&Grow, MachineInstr::FrameSetup);
    CFI.buildDefCFAOffset(16);
    CFI.buildOffset(X86::RBP, -16);
  }
  if (LargeFrame)
    BuildMI(&Grow, DL, TII.get(X86::MOV64rr), X86::RBP).addReg(X86::R11);
  else
    addRegOffset(BuildMI(&Grow, DL, TII.get(X86::LEA64r), X86::RBP),
                 X86::RSP, false, 8 - int64_t(Size));

  if (MF.getTarget().getCodeModel() == CodeModel::Large) {
    BuildMI(&Grow, DL, TII.get(X86::MOV64ri), X86::R11)
        .addExternalSymbol(kROGStackCheckFn);
    BuildMI(&Grow, DL, TII.get(X86::CALL64r))
        .addReg(X86::R11, RegState::Kill)
        .addUse(X86::RBP, RegState::ImplicitKill);
  } else {
    BuildMI(&Grow, DL, TII.get(X86::CALL64pcrel32))
        .addExternalSymbol(kROGStackCheckFn)
        .addUse(X86::RBP, RegState::ImplicitKill);
  }

  Blocks->emitEntryStackMap(
      X86::RSP, MF.getInfo<X86MachineFunctionInfo>()->getArgumentStackSize());

  BuildMI(&Grow, DL, TII.get(X86::POP64r), X86::RBP);
  if (MF.needsFrameMoves()) {
    CFIInstBuilder CFI(&Grow, MachineInstr::FrameDestroy);
    CFI.buildDefCFAOffset(8);
    CFI.buildRestore(X86::RBP);
  }
  BuildMI(&Grow, DL, TII.get(X86::JMP_1)).addMBB(&Body);
  return true;
}

namespace {
class X86ExpandROGStackCheck : public MachineFunctionPass {
public:
  static char ID;
  X86ExpandROGStackCheck() : MachineFunctionPass(ID) {}
  bool runOnMachineFunction(MachineFunction &MF) override {
    return expandROGStackCheck(MF);
  }
};
} // namespace

char X86ExpandROGStackCheck::ID = 0;
INITIALIZE_PASS(X86ExpandROGStackCheck, "x86-expand-rog-stack-check",
                "Expand X86 ROG stack checks", false, false)

FunctionPass *llvm::createX86ExpandROGStackCheckPass() {
  return new X86ExpandROGStackCheck();
}

PreservedAnalyses X86ExpandROGStackCheckPass::run(
    MachineFunction &MF, MachineFunctionAnalysisManager &) {
  return expandROGStackCheck(MF) ? PreservedAnalyses::none()
                                 : PreservedAnalyses::all();
}
