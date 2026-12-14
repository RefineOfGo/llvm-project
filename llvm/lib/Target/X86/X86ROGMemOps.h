//===- X86ROGMemOps.h - ROG memory calls ------------------------*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#ifndef LLVM_LIB_TARGET_X86_X86ROGMEMOPS_H
#define LLVM_LIB_TARGET_X86_X86ROGMEMOPS_H

#include "llvm/IR/CallingConv.h"

namespace llvm {
class MachineIRBuilder;
class MachineInstrBuilder;
class MachineOperand;
class SDLoc;
class SDValue;
class SelectionDAG;

/// Return the dispatch target for a ROG memory call, or Callee unchanged.
SDValue lowerROGMemOpCallee(SDValue Callee, CallingConv::ID CC,
                            SelectionDAG &DAG, const SDLoc &DL);

/// Leave MIB empty for ordinary calls. Return false if GlobalISel must fall
/// back to SelectionDAG for this call.
bool tryBuildROGMemOpCall(MachineIRBuilder &Builder,
                          const MachineOperand &Callee, CallingConv::ID CC,
                          MachineInstrBuilder &MIB);
} // namespace llvm

#endif
