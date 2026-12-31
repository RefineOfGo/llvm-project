//===- RISCVExpandROGStackCheck.cpp - Expand ROG stack checks -------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "RISCV.h"
#include "RISCVFrameLowering.h"
#include "RISCVInstrInfo.h"
#include "RISCVMachineFunctionInfo.h"
#include "RISCVSubtarget.h"
#include "llvm/CodeGen/CFIInstBuilder.h"
#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/ROGStackCheck.h"
#include "llvm/Target/ROGRuntimeSymbols.h"

using namespace llvm;

namespace {
class RISCVExpandROGStackCheck : public MachineFunctionPass {
public:
  static char ID;
  RISCVExpandROGStackCheck() : MachineFunctionPass(ID) {}

  StringRef getPassName() const override {
    return "RISC-V expand ROG stack check";
  }
  bool runOnMachineFunction(MachineFunction &MF) override;
};
} // namespace

char RISCVExpandROGStackCheck::ID = 0;
INITIALIZE_PASS(RISCVExpandROGStackCheck, "riscv-expand-rog-stack-check",
                "RISC-V expand ROG stack check", false, false)

bool RISCVExpandROGStackCheck::runOnMachineFunction(MachineFunction &MF) {
  auto Blocks = ROGStackCheck::split(MF, RISCV::ROG_STACK_CHECK);
  if (!Blocks)
    return false;

  auto &[Check, Body, Grow, Size] = *Blocks;
  const auto *TII = MF.getSubtarget<RISCVSubtarget>().getInstrInfo();
  constexpr MCPhysReg SP = RISCV::X2, TP = RISCV::X4, RA = RISCV::X1;
  constexpr MCPhysReg FP = RISCV::X8, Limit = RISCV::X5, Needed = RISCV::X6;
  DebugLoc DL;

  // LLD reserves the first two words at TP in the main executable. Shared
  // objects use the same stack limit without a TLS relocation or resolver.
  BuildMI(&Check, DL, TII->get(RISCV::LD), Limit).addReg(TP).addImm(0);
  const bool Large = Size >= kROGStackRedZoneSize;
  if (Large) {
    if (isInt<12>(-int64_t(Size)))
      BuildMI(&Check, DL, TII->get(RISCV::ADDI), Needed)
          .addReg(SP)
          .addImm(-int64_t(Size));
    else {
      TII->movImm(Check, Check.end(), DL, Needed, Size);
      BuildMI(&Check, DL, TII->get(RISCV::SUB), Needed)
          .addReg(SP)
          .addReg(Needed, RegState::Kill);
    }
    Grow.addLiveIn(Needed);
  }
  // Grow if the requested SP (the incoming SP for small frames) <= limit.
  BuildMI(&Check, DL, TII->get(RISCV::BGEU))
      .addReg(Limit, RegState::Kill)
      .addReg(Large ? Needed : SP)
      .addMBB(&Grow);

  // Only the slow path saves the incoming frame record. Pass the requested
  // SP in s0 so a PLT entry cannot destroy it. The runtime must preserve
  // incoming arguments and return with sp pointing at the (possibly moved)
  // record.
  Grow.addLiveIn(RA);
  Grow.addLiveIn(FP);
  Grow.sortUniqueLiveIns();
  CFIInstBuilder CFI(&Grow, MachineInstr::NoFlags);
  // Grow is laid out after the body, which can end in a noreturn call
  // with the normal frame's spill rules still active. The branch to Grow
  // precedes the prologue, so none of those saves have happened.
  CFI.buildDefCFA(SP, 0);
  for (const auto &CS : MF.getFrameInfo().getCalleeSavedInfo()) {
    MCRegister Reg = CS.getReg();
    if (RISCV::GPRPairRegClass.contains(Reg)) {
      const auto *TRI = MF.getSubtarget().getRegisterInfo();
      CFI.buildRestore(TRI->getSubReg(Reg, RISCV::sub_gpr_even));
      CFI.buildRestore(TRI->getSubReg(Reg, RISCV::sub_gpr_odd));
    } else {
      CFI.buildRestore(Reg);
    }
  }
  BuildMI(&Grow, DL, TII->get(RISCV::ADDI), SP).addReg(SP).addImm(-16);
  CFI.buildDefCFA(SP, 16);
  BuildMI(&Grow, DL, TII->get(RISCV::SD)).addReg(FP).addReg(SP).addImm(0);
  CFI.buildOffset(FP, -16);
  BuildMI(&Grow, DL, TII->get(RISCV::SD)).addReg(RA).addReg(SP).addImm(8);
  CFI.buildOffset(RA, -8);
  // Like AArch64, include the temporary record in the small-frame request.
  BuildMI(&Grow, DL, TII->get(RISCV::ADDI), FP)
      .addReg(Large ? Needed : SP)
      .addImm(Large ? 0 : -int64_t(Size));
  BuildMI(&Grow, DL, TII->get(RISCV::PseudoCALL))
      .addExternalSymbol(kROGStackCheckFn, RISCVII::MO_CALL)
      .addReg(FP, RegState::ImplicitKill);
  Blocks->emitEntryStackMap(
      SP, MF.getInfo<RISCVMachineFunctionInfo>()->getIncomingArgSize());

  BuildMI(&Grow, DL, TII->get(RISCV::LD), FP).addReg(SP).addImm(0);
  CFI.buildRestore(FP);
  BuildMI(&Grow, DL, TII->get(RISCV::LD), RA).addReg(SP).addImm(8);
  CFI.buildRestore(RA);
  BuildMI(&Grow, DL, TII->get(RISCV::ADDI), SP).addReg(SP).addImm(16);
  CFI.buildDefCFA(SP, 0);
  BuildMI(&Grow, DL, TII->get(RISCV::PseudoBR)).addMBB(&Body);
  return true;
}

FunctionPass *llvm::createRISCVExpandROGStackCheckPass() {
  return new RISCVExpandROGStackCheck();
}
