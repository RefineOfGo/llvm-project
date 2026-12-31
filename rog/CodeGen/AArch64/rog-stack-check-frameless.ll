; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs < %s | FileCheck %s

declare void @callee()
define void @nosplit() uwtable {
  call void @callee()
  ret void
}

; No stack check is emitted for a frameless leaf.
define void @leaf() "rog-stack-check" {
  ret void
}

; CHECK-LABEL: leaf:
; CHECK-NOT: mrs
; CHECK-NOT: stp
; CHECK: ret

; A leaf with a spill needs a guard, but no frame record on the fast path.
define i64 @spill(i64 %v) uwtable "frame-pointer"="non-leaf" "rog-stack-check" {
; CHECK-LABEL: spill:
; CHECK: cmp sp, x17
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK-NOT: stp fp, lr
; CHECK: sub sp, sp, #16
; CHECK-NOT: stp fp, lr
; CHECK: ret
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: sub fp, sp, #16
; CHECK-NEXT: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
  %slot = alloca i64
  store volatile i64 %v, ptr %slot
  ret i64 %v
}

; For a zero-frame tail call, request the SP after saving FP/LR.
define void @tail() uwtable "frame-pointer"="non-leaf" "rog-stack-check" {
; CHECK-LABEL: tail:
; CHECK: cmp sp, x17
; CHECK: b.ls [[TAILGROW:\.LBB[0-9_]+]]
; CHECK-NOT: stp
; CHECK: b callee
; CHECK: [[TAILGROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK-NEXT: .cfi_def_cfa wsp, 16
; CHECK-NEXT: .cfi_offset w29, -16
; CHECK-NEXT: .cfi_offset w30, -8
; CHECK-NEXT: sub fp, sp, #0
; CHECK-NEXT: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
  tail call void @callee()
  ret void
}
