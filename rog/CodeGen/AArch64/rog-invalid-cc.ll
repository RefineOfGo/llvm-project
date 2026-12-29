; RUN: split-file %s %t
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/normal.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/cold.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/call.ll 2>&1 | FileCheck %s
; RUN: not --crash llc -mtriple=aarch64-unknown-linux-gnu < %t/cold-call.ll 2>&1 | FileCheck %s
; RUN: llc -mtriple=arm64-apple-darwin -verify-machineinstrs < %t/normal.ll -o /dev/null
; RUN: llc -mtriple=arm64-apple-darwin -verify-machineinstrs < %t/cold.ll -o /dev/null
; CHECK: LLVM ERROR: AArch64 ROG calling conventions require aarch64-rog-linux-gnu or Darwin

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
