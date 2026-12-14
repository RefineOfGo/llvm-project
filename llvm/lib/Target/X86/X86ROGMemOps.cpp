//===- X86ROGMemOps.cpp - ROG memory calls --------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "X86ROGMemOps.h"
#include "X86ISelLowering.h"
#include "X86Subtarget.h"
#include "llvm/ADT/StringSwitch.h"
#include "llvm/CodeGen/GlobalISel/MachineIRBuilder.h"
#include "llvm/CodeGen/SelectionDAG.h"
#include "llvm/IR/Function.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Target/TargetMachine.h"

using namespace llvm;

static cl::opt<bool> ROGMemOps(
    "rog-memops", cl::Hidden, cl::init(false),
    cl::desc("Lower memory calls to the ROG runtime on Linux x86-64"));

// Only direct calls are eligible. The runtime takes the original libc
// functions' addresses to initialize its fallback dispatch slots.
static const char *getROGMemOp(const X86Subtarget &ST, CallingConv::ID CC,
                               const GlobalValue *GV,
                               StringRef ExternalName = {}) {
  if (!ST.isTarget64BitLP64() || !ST.isTargetLinux() ||
      (CC != CallingConv::C && CC != CallingConv::X86_64_SysV))
    return nullptr;
  if (GV &&
      (!isa<Function>(GV) || !GV->isDeclaration() || !GV->hasExternalLinkage()))
    return nullptr;
  return StringSwitch<const char *>(GV ? GV->getName() : ExternalName)
      .Case("memcpy", "rog_memcpy_slot")
      .Case("memmove", "rog_memmove_slot")
      .Case("memcmp", "rog_memcmp_slot")
      .Case("bcmp", "rog_bcmp_slot")
      .Default(nullptr);
}

// Keep intrinsic expansion and libcall optimizations intact until the call
// survives selection. Handle both IR calls and DAG-generated libcalls.
SDValue llvm::lowerROGMemOpCallee(SDValue Callee, CallingConv::ID CC,
                                  SelectionDAG &DAG, const SDLoc &DL) {
  if (!ROGMemOps)
    return Callee;

  const auto &ST = DAG.getSubtarget<X86Subtarget>();
  const char *Name = nullptr;
  if (auto *GA = dyn_cast<GlobalAddressSDNode>(Callee)) {
    if (!GA->getOffset())
      Name = getROGMemOp(ST, CC, GA->getGlobal());
  } else if (auto *ES = dyn_cast<ExternalSymbolSDNode>(Callee)) {
    Name = getROGMemOp(ST, CC, nullptr, ES->getSymbol());
  }
  if (!Name)
    return Callee;

  // Use a writable runtime slot in place of libc's GOT entry. The slot
  // always holds a valid target, including before runtime initialization.
  EVT VT = Callee.getValueType();
  SDValue Slot;
  if (DAG.getTarget().getCodeModel() == CodeModel::Large) {
    // Slots are local to the executable. Address them relative to the
    // GOT base in PIC code to avoid another pointer load through the GOT.
    unsigned char Flags = ST.classifyLocalReference(nullptr);
    Slot = DAG.getNode(X86ISD::Wrapper, DL, VT,
                       DAG.getTargetExternalSymbol(Name, VT, Flags));
    if (Flags == X86II::MO_GOTOFF)
      Slot = DAG.getNode(ISD::ADD, DL, VT,
                         DAG.getNode(X86ISD::GlobalBaseReg, DL, VT), Slot);
  } else {
    Slot = DAG.getNode(X86ISD::WrapperRIP, DL, VT,
                       DAG.getTargetExternalSymbol(Name, VT));
  }
  // Only the call target is observable here. The runtime may replace
  // libc at startup, but either implementation remains valid for every
  // call, so a caller may reuse its choice across initialization.
  return DAG.getLoad(
      VT, DL, DAG.getEntryNode(), Slot, MachinePointerInfo(), Align(8),
      MachineMemOperand::MOInvariant | MachineMemOperand::MODereferenceable);
}

bool llvm::tryBuildROGMemOpCall(MachineIRBuilder &Builder,
                                const MachineOperand &Callee,
                                CallingConv::ID CC, MachineInstrBuilder &MIB) {
  if (!ROGMemOps || !(Callee.isGlobal() || Callee.isSymbol()) ||
      Callee.getOffset())
    return true;

  MachineFunction &MF = Builder.getMF();
  const auto *GV = Callee.isGlobal() ? Callee.getGlobal() : nullptr;
  const char *Slot = getROGMemOp(MF.getSubtarget<X86Subtarget>(), CC, GV,
                                 GV ? "" : Callee.getSymbolName());
  if (!Slot)
    return true;
  if (MF.getTarget().getCodeModel() == CodeModel::Large)
    return false;

  MIB = Builder.buildInstrNoInsert(X86::CALL64m);
  MIB.addReg(X86::RIP).addImm(1).addReg(0).addExternalSymbol(Slot).addReg(0);
  return true;
}
