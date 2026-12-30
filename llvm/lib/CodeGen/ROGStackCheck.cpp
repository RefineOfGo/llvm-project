//===- ROGStackCheck.cpp - ROG entry stack checks --------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "llvm/CodeGen/ROGStackCheck.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/StackMaps.h"
#include "llvm/CodeGen/TargetInstrInfo.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Target/ROGRuntimeSymbols.h"

using namespace llvm;

std::optional<ROGStackCheck> ROGStackCheck::split(MachineFunction &MF,
                                                  unsigned Opcode) {
  if (!MF.shouldEmitStackCheckROG() ||
      !MF.getFrameInfo().needsSplitStackProlog())
    return std::nullopt;

  MachineBasicBlock &Check = MF.front();
  auto MI = llvm::find_if(Check, [Opcode](const MachineInstr &MI) {
    return MI.getOpcode() == Opcode;
  });
  if (MI == Check.end())
    report_fatal_error("Missing ROG stack check in " + MF.getName());

  const uint64_t StackSize = MI->getOperand(0).getImm();
  MachineBasicBlock *Body = Check.splitAt(*MI, /*UpdateLiveIns=*/true);
  if (Body == &Check) {
    // The pseudo can end the entry block when the body starts at a loop
    // header. Reuse the existing fallthrough and its section markers.
    Body = Check.getFallThrough();
    if (!Body || Check.succ_size() != 1 || !Check.sameSection(Body))
      report_fatal_error("Missing continuation for ROG stack check in " +
                         MF.getName());
  } else {
    // PEI places incoming parameter locations before the check. We split
    // after LiveDebugValues, and debug ranges end at block boundaries.
    // Both paths preserve the arguments, so restart their locations in
    // the new body. An existing fallthrough already has its own locations.
    auto Insert = Body->begin();
    for (const auto &I : make_range(Check.begin(), MI))
      if (I.isDebugValue())
        Body->insert(Insert, MF.CloneMachineInstr(&I));

    Body->setSectionID(Check.getSectionID());
    Body->setIsEndSection(Check.isEndSection());
    Check.setIsEndSection(false);
  }
  MI->eraseFromParent();
  Check.setSuccProbability(Check.succ_begin(), BranchProbability::getOne());

  // Keep the cold call at the end of the entry section. The entry stack map
  // uses a return PC relative to the function symbol.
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

  Check.addSuccessor(Grow, BranchProbability::getZero());
  Grow->addSuccessor(Body, BranchProbability::getOne());

  return ROGStackCheck{Check, *Body, *Grow, StackSize};
}

void ROGStackCheck::emitEntryStackMap(Register SP, unsigned ArgBytes) const {
  MachineFunction &MF = *Grow.getParent();
  if (!MF.getFunction().hasGC())
    return;

  const auto *TII = MF.getSubtarget().getInstrInfo();
  auto Map = BuildMI(&Grow, DebugLoc(), TII->get(TargetOpcode::STACKMAP))
                 .addImm(kROGPrologueEntryStackMapID)
                 .addImm(0);
  // Both ABIs place the saved FP and return address below the stack arguments.
  if (ArgBytes)
    Map.addImm(StackMaps::DirectMemRefOp)
        .addReg(SP)
        .addImm(16)
        .addImm(StackMaps::ConstantOp)
        .addImm(ArgBytes);
}
