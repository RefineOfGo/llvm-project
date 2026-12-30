//===- ROGStackCheck.h - ROG entry stack checks ----------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#ifndef LLVM_CODEGEN_ROGSTACKCHECK_H
#define LLVM_CODEGEN_ROGSTACKCHECK_H

#include "llvm/Support/Compiler.h"
#include <cstdint>
#include <optional>

namespace llvm {
class MachineBasicBlock;
class MachineFunction;
class Register;

/// The guard falls through to the native prologue. The growth path returns
/// to that same prologue with the original entry state.
struct ROGStackCheck {
  MachineBasicBlock &Check;
  MachineBasicBlock &Body;
  MachineBasicBlock &Grow;
  uint64_t StackSize;

  /// Split the target pseudo after basic block section placement. Operand
  /// zero holds the target's required stack size, including any alignment.
  LLVM_ABI static std::optional<ROGStackCheck> split(MachineFunction &MF,
                                                     unsigned Opcode);

  /// Emit immediately after the growth call, before restoring the frame.
  LLVM_ABI void emitEntryStackMap(Register SP, unsigned ArgBytes) const;
};
} // namespace llvm

#endif
