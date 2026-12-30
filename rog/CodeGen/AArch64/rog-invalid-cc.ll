; RUN: split-file %s %t
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/normal.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/cold.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/call.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/cold-call.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=arm64-apple-darwin < %t/normal.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=arm64-apple-darwin < %t/cold.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=arm64-apple-darwin < %t/call.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=arm64-apple-darwin < %t/cold-call.ll 2>&1 | FileCheck %s
; CHECK: LLVM ERROR: AArch64 ROG calling conventions require aarch64-rog-linux-gnu

;--- normal.ll
define rogcc void @normal() {
  ret void
}

;--- cold.ll
define rog_coldcc void @cold() {
  ret void
}

;--- call.ll
declare rogcc void @normal()
define void @caller() {
  call rogcc void @normal()
  ret void
}

;--- cold-call.ll
declare rog_coldcc void @cold()
define void @caller() {
  call rog_coldcc void @cold()
  ret void
}
