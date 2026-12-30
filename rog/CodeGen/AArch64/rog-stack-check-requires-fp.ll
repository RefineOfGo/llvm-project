; RUN: split-file %s %t
; RUN: not --crash llc -O0 -mtriple=aarch64-rog-linux-gnu < %t/lr.ll 2>&1 | FileCheck %s --check-prefix=LR
; RUN: not --crash llc -O3 -mtriple=aarch64-rog-linux-gnu < %t/lr.ll 2>&1 | FileCheck %s --check-prefix=LR
; RUN: not --crash llc -O3 -mtriple=aarch64-rog-linux-gnu < %t/paired.ll 2>&1 | FileCheck %s --check-prefix=PAIRED
; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs < %t/unchecked.ll -o /dev/null

; Reject the missing FP before CFI insertion, even if the body and temporary
; frame would happen to spill LR at the same offset.
; LR: LLVM ERROR: AArch64 ROG stack checks require a frame pointer in lr_only
; PAIRED: LLVM ERROR: AArch64 ROG stack checks require a frame pointer in paired

;--- lr.ll
declare void @callee()
define void @lr_only() uwtable "rog-stack-check" {
  call void @callee()
  ret void
}

;--- paired.ll
declare void @use(ptr)
define rogcc void @paired() uwtable "rog-stack-check" {
  %x = alloca [32 x i8], align 16
  call void asm sideeffect "", "~{x19},~{x20}"()
  call void @use(ptr %x)
  ret void
}

;--- unchecked.ll
declare void @callee()
define void @nosplit() uwtable {
  call void @callee()
  ret void
}

; No stack check is emitted for a frameless leaf.
define void @leaf() "rog-stack-check" {
  ret void
}
