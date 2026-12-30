//===- AArch64ExpandROGStackCheck.cpp - Expand ROG stack checks -----------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// Split the guard from the native prologue after block placement. Only the
// growth edge saves the incoming FP/LR pair and passes the requested SP in FP.
//
//===----------------------------------------------------------------------===//

#include "AArch64.h"
#include "AArch64FrameLowering.h"
#include "AArch64InstrInfo.h"
#include "AArch64MachineFunctionInfo.h"
#include "AArch64Subtarget.h"
#include "MCTargetDesc/AArch64AddressingModes.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/CodeGen/CFIInstBuilder.h"
#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/StackMaps.h"
#include "llvm/IR/Module.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Target/ROGRuntimeSymbols.h"
#include "llvm/Target/TargetMachine.h"

using namespace llvm;

namespace {
class AArch64ExpandROGStackCheck : public MachineFunctionPass {
public:
  static char ID;
  AArch64ExpandROGStackCheck() : MachineFunctionPass(ID) {}

  StringRef getPassName() const override {
    return "AArch64 expand ROG stack check";
  }

  bool runOnMachineFunction(MachineFunction &MF) override;
};
} // end anonymous namespace

char AArch64ExpandROGStackCheck::ID = 0;

INITIALIZE_PASS(AArch64ExpandROGStackCheck, "aarch64-expand-rog-stack-check",
                "AArch64 expand ROG stack check", false, false)

static void emitStackLimitLoad(MachineBasicBlock &Check,
                               const AArch64InstrInfo *TII) {
  MachineFunction &MF = *Check.getParent();
  DebugLoc DL;
  const auto *GV =
      MF.getFunction().getParent()->getGlobalVariable(kROGStackLimit);
  if (!GV)
    report_fatal_error("Missing rog_stack_limit declaration");
  if (MF.getTarget().getTLSModel(GV) == TLSModel::InitialExec) {
    BuildMI(&Check, DL, TII->get(AArch64::MOVbaseTLS), AArch64::X16);
    BuildMI(&Check, DL, TII->get(AArch64::ADRP), AArch64::X17)
        .addGlobalAddress(GV, 0, AArch64II::MO_TLS | AArch64II::MO_PAGE);
    BuildMI(&Check, DL, TII->get(AArch64::LDRXui), AArch64::X17)
        .addReg(AArch64::X17, RegState::Kill)
        .addGlobalAddress(GV, 0, AArch64II::MO_TLS | AArch64II::MO_PAGEOFF |
                                     AArch64II::MO_NC);
    BuildMI(&Check, DL, TII->get(AArch64::ADDXrr), AArch64::X17)
        .addReg(AArch64::X16, RegState::Kill)
        .addReg(AArch64::X17, RegState::Kill);
    BuildMI(&Check, DL, TII->get(AArch64::LDRXui), AArch64::X17)
        .addReg(AArch64::X17, RegState::Kill)
        .addImm(0);
  } else {
    // Local-exec uses 24-bit TLS by default.
    unsigned Size = MF.getTarget().Options.TLSSize;
    if (Size != 0 && Size != 12 && Size != 24)
      report_fatal_error("Unsupported AArch64 ROG TLS size");
    BuildMI(&Check, DL, TII->get(AArch64::MOVbaseTLS), AArch64::X17);
    unsigned Flags = AArch64II::MO_TLS | AArch64II::MO_PAGEOFF;
    if (Size != 12) {
      BuildMI(&Check, DL, TII->get(AArch64::ADDXri), AArch64::X17)
          .addReg(AArch64::X17, RegState::Kill)
          .addGlobalAddress(GV, 0, AArch64II::MO_TLS | AArch64II::MO_HI12)
          .addImm(12);
      Flags |= AArch64II::MO_NC;
    }
    BuildMI(&Check, DL, TII->get(AArch64::LDRXui), AArch64::X17)
        .addReg(AArch64::X17, RegState::Kill)
        .addGlobalAddress(GV, 0, Flags);
  }
}

// Compute the requested SP in X16. AArch64 SUB accepts a 12-bit immediate
// with an optional 12-bit shift.
static void emitRequestedSP(MachineBasicBlock &MBB, uint64_t Size,
                            const AArch64InstrInfo *TII) {
  DebugLoc DL;
  if (Size > 0xffffff) {
    BuildMI(&MBB, DL, TII->get(AArch64::MOVi64imm), AArch64::X16).addImm(Size);
    BuildMI(&MBB, DL, TII->get(AArch64::SUBSXrx64), AArch64::X16)
        .addUse(AArch64::SP)
        .addUse(AArch64::X16, RegState::Kill)
        .addImm(AArch64_AM::getArithExtendImm(AArch64_AM::UXTX, 0));
    return;
  }

  const bool HasHigh = Size > 0xfff;
  if (HasHigh)
    BuildMI(&MBB, DL, TII->get(AArch64::SUBXri), AArch64::X16)
        .addUse(AArch64::SP)
        .addImm(Size >> 12)
        .addImm(12);
  if (!HasHigh || (Size & 0xfff))
    BuildMI(&MBB, DL, TII->get(AArch64::SUBXri), AArch64::X16)
        .addUse(HasHigh ? AArch64::X16 : AArch64::SP, getKillRegState(HasHigh))
        .addImm(Size & 0xfff)
        .addImm(0);
}

static void emitStackCheck(MachineBasicBlock &Check, MachineBasicBlock &Grow,
                           uint64_t StackSize, const AArch64InstrInfo *TII) {
  DebugLoc DL;
  // Small frames can defer computing the requested SP until the growth edge.
  if (StackSize >= kROGStackRedZoneSize) {
    emitRequestedSP(Check, StackSize, TII);
    Grow.addLiveIn(AArch64::X16);
    BuildMI(&Check, DL, TII->get(AArch64::SUBSXrr), AArch64::XZR)
        .addUse(AArch64::X16)
        .addUse(AArch64::X17, RegState::Kill);
  } else {
    // The extended register form encodes SP instead of XZR.
    BuildMI(&Check, DL, TII->get(AArch64::SUBSXrx64), AArch64::XZR)
        .addUse(AArch64::SP)
        .addUse(AArch64::X17, RegState::Kill)
        .addImm(AArch64_AM::getArithExtendImm(AArch64_AM::UXTX, 0));
  }

  BuildMI(&Check, DL, TII->get(AArch64::Bcc))
      .addImm(AArch64CC::LS)
      .addMBB(&Grow);
}

static void emitMorestack(MachineBasicBlock &Grow, MachineBasicBlock &Body,
                          uint64_t StackSize, const AArch64InstrInfo *TII) {
  MachineFunction &MF = *Grow.getParent();
  DebugLoc DL;

  // A PLT entry or range-extension thunk can clobber X16 and X17. Pass the
  // requested SP in FP after saving the caller's frame record. Keep CFA
  // SP-relative until the original FP and LR are restored.
  CFIInstBuilder CFI(&Grow, MachineInstr::NoFlags);
  BuildMI(&Grow, DL, TII->get(AArch64::STPXpre), AArch64::SP)
      .addUse(AArch64::FP)
      .addUse(AArch64::LR)
      .addUse(AArch64::SP)
      .addImm(-2);
  CFI.buildDefCFA(AArch64::SP, 16);
  CFI.buildOffset(AArch64::FP, -16);
  CFI.buildOffset(AArch64::LR, -8);
  if (StackSize >= kROGStackRedZoneSize)
    BuildMI(&Grow, DL, TII->get(AArch64::ORRXrs), AArch64::FP)
        .addUse(AArch64::XZR)
        .addUse(AArch64::X16, RegState::Kill)
        .addImm(0);
  else
    BuildMI(&Grow, DL, TII->get(AArch64::SUBXri), AArch64::FP)
        .addUse(AArch64::SP)
        .addImm(StackSize - 16)
        .addImm(0);
  BuildMI(&Grow, DL, TII->get(AArch64::BL))
      .addExternalSymbol(kROGStackCheckFn)
      .addUse(AArch64::FP, RegState::ImplicitKill);

  // Incoming stack arguments start above the temporary frame record.
  if (MF.getFunction().hasGC()) {
    MachineInstrBuilder Map =
        BuildMI(&Grow, DL, TII->get(TargetOpcode::STACKMAP))
            .addImm(kROGPrologueEntryStackMapID)
            .addImm(0);
    if (unsigned Bytes =
            MF.getInfo<AArch64FunctionInfo>()->getBytesInStackArgArea())
      Map.addImm(StackMaps::DirectMemRefOp)
          .addReg(AArch64::SP)
          .addImm(16)
          .addImm(StackMaps::ConstantOp)
          .addImm(Bytes);
  }

  BuildMI(&Grow, DL, TII->get(AArch64::LDPXpost), AArch64::SP)
      .addDef(AArch64::FP)
      .addDef(AArch64::LR)
      .addUse(AArch64::SP)
      .addImm(2);
  CFI.buildDefCFA(AArch64::SP, 0);
  CFI.buildRestore(AArch64::FP);
  CFI.buildRestore(AArch64::LR);

  BuildMI(&Grow, DL, TII->get(AArch64::B)).addMBB(&Body);
}

bool AArch64ExpandROGStackCheck::runOnMachineFunction(MachineFunction &MF) {
  if (!MF.shouldEmitStackCheckROG() ||
      !MF.getFrameInfo().needsSplitStackProlog())
    return false;

  MachineBasicBlock &Check = MF.front();
  auto MI = llvm::find_if(Check, [](const MachineInstr &MI) {
    return MI.getOpcode() == AArch64::ROG_STACK_CHECK;
  });
  if (MI == Check.end())
    report_fatal_error("Missing AArch64 ROG stack check in " + MF.getName());

  const uint64_t StackSize = MI->getOperand(0).getImm();
  MachineBasicBlock *Body = Check.splitAt(*MI, /*UpdateLiveIns=*/true);
  if (Body == &Check)
    report_fatal_error("Missing continuation for ROG stack check in " +
                       MF.getName());
  MI->eraseFromParent();
  Check.setSuccProbability(Check.succ_begin(), BranchProbability::getOne());

  // Keep the cold call at the end of the entry section. The entry stack map
  // uses a return PC relative to the function symbol.
  Body->setSectionID(Check.getSectionID());
  Body->setIsEndSection(Check.isEndSection());
  Check.setIsEndSection(false);
  auto End = Body->getIterator();
  while (std::next(End) != MF.end() && End->sameSection(&*std::next(End)))
    ++End;
  auto *Grow = MF.CreateMachineBasicBlock();
  Grow->setSectionID(Check.getSectionID());
  Grow->setIsEndSection(End->isEndSection());
  End->setIsEndSection(false);
  MF.insert(std::next(End), Grow);
  for (const auto &LI : Body->liveins())
    Grow->addLiveIn(LI);

  Grow->addLiveIn(AArch64::LR);

  Check.addSuccessor(Grow, BranchProbability::getZero());
  Grow->addSuccessor(Body, BranchProbability::getOne());

  const auto &ST = MF.getSubtarget<AArch64Subtarget>();
  // Synchronous CFI can still describe the preceding block's spills.
  const auto *TFL = ST.getFrameLowering();
  if (!TFL->enableFullCFIFixup(MF))
    TFL->resetCFIToInitialState(*Grow);

  const auto *TII = ST.getInstrInfo();
  emitStackLimitLoad(Check, TII);
  emitStackCheck(Check, *Grow, StackSize, TII);
  Grow->sortUniqueLiveIns();
  emitMorestack(*Grow, *Body, StackSize, TII);

  // The guard can contain MOVbaseTLS and MOVi64imm.
  AArch64ExpandPseudoPass::expandMBB(Check);
  return true;
}

FunctionPass *llvm::createAArch64ExpandROGStackCheckPass() {
  return new AArch64ExpandROGStackCheck();
}
