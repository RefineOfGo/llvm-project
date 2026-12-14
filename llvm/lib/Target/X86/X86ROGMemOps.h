//===- X86ROGMemOps.h - ROG memory calls ------------------------*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#ifndef LLVM_LIB_TARGET_X86_X86ROGMEMOPS_H
#define LLVM_LIB_TARGET_X86_X86ROGMEMOPS_H

#include "llvm/ADT/StringRef.h"
#include "llvm/IR/CallingConv.h"

namespace llvm {
class GlobalValue;
class X86Subtarget;

// Only direct calls are eligible. The runtime takes the original libc
// functions' addresses to initialize its fallback dispatch slots.
const char *getROGMemOp(const X86Subtarget &ST, CallingConv::ID CC,
                        const GlobalValue *GV, StringRef ExternalName = {});
} // namespace llvm

#endif
