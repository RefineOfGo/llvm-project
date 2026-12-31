; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -O3 -verify-machineinstrs -basic-block-sections=all -filetype=obj < %s -o /dev/null
target triple = "aarch64-rog-linux-gnu"

; Incoming arguments are at FP + 16 in the body and SP + 16 after the
; temporary push on the growth edge. Only the growth edge calls morestack.
define rogcc void @grow(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i64 %i) uwtable "frame-pointer"="all" "rog-stack-check" gc "rog" {
; CHECK-LABEL: grow:
; CHECK-NOT: stp
; CHECK: cmp sp, x17
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK-NEXT: [[BODY:\.LBB[0-9_]+]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: .cfi_def_cfa w29, 16
; CHECK: ldr x0, [fp, #16]
; CHECK: ret
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK-NEXT: .cfi_def_cfa wsp, 16
; CHECK-NEXT: .cfi_offset w29, -16
; CHECK-NEXT: .cfi_offset w30, -8
; CHECK: sub fp, sp, #16
; CHECK: bl rog_morestack_abi
; CHECK-NEXT: [[RET:\.Ltmp[0-9]+]]:
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
; CHECK: b [[BODY]]
  call void @callee(i64 %i)
  ret void
}
declare void @callee(i64)

; The cold growth block follows the throwing call and its landing pad.
declare i32 @personality(...)
declare rogcc void @fail() noreturn
declare rogcc void @recover()
define rogcc void @test_eh(i1 %cond) uwtable "rog-stack-check" "frame-pointer"="all" gc "rog" personality ptr @personality {
; CHECK-LABEL: test_eh:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: .cfi_def_cfa w29, 16
; CHECK: bl normal_call
; CHECK: ret
; CHECK: .cfi_restore_state
; CHECK: bl fail
; CHECK-NOT: .cfi_same_value w30
; CHECK-NOT: .cfi_def_cfa wsp
; CHECK: bl recover
; CHECK: ret
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: sub fp, sp, #16
; CHECK: bl rog_morestack_abi
entry:
  br i1 %cond, label %try, label %normal
normal:
  call void @normal_call()
  ret void
try:
  invoke rogcc void @fail() to label %dead unwind label %catch
dead:
  unreachable
catch:
  %lp = landingpad { ptr, i32 } cleanup
  call rogcc void @recover()
  ret void
}

declare void @normal_call()
declare void @use(ptr)

; The guard computes the requested SP before any part of the frame is saved.
define void @large() uwtable "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: large:
; CHECK-NOT: stp
; CHECK: sub x16, sp, #1, lsl #12
; CHECK: sub x16, x16, #48
; CHECK: cmp x16, x17
; CHECK: str x28, [sp, #-48]!
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_offset w19, -24
; CHECK: sub sp, sp, #1, lsl #12
; CHECK: bl use
; CHECK: ldp fp, lr, [sp, #32]
; CHECK: ret
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: mov fp, x16
; CHECK-NOT: .cfi_offset w19
; CHECK: bl rog_morestack_abi
  %x = alloca [4096 x i8], align 16
  call void asm sideeffect "", "~{x19},~{x20}"()
  call void @use(ptr %x)
  ret void
}

; A frame above 24 bits needs a materialized size. The late guard must
; expand MOVi64imm even though the normal pseudo expansion has already run.
define void @huge() uwtable "frame-pointer"="all" "rog-stack-check" gc "rog" {
; CHECK-LABEL: huge:
; CHECK: mov x16,
; CHECK: movk x16, #512, lsl #16
; CHECK: subs x16, sp, x16
; CHECK: cmp x16, x17
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: mov fp, x16
; CHECK: bl rog_morestack_abi
  %x = alloca [33554432 x i8], align 16
  call void @use(ptr %x)
  ret void
}

; Shrink wrapping leaves the early return frameless. Both successors
; run with the original LR and SP restored by morestack.
define void @shrink_wrapped(i1 %cond) uwtable "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: shrink_wrapped:
; CHECK-NOT: stp fp, lr
; CHECK: cmp sp, x17
; CHECK: [[BODY:\.LBB[0-9_]+]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: bl normal_call
; CHECK: ret
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: sub fp, sp, #16
; CHECK: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
; CHECK: b [[BODY]]
entry:
  br i1 %cond, label %call, label %return
call:
  call void @normal_call()
  br label %return
return:
  ret void
}

; A body that reads the incoming LR must not see the return PC of BLR.
declare ptr @llvm.returnaddress(i32 immarg)
define rogcc ptr @getlr() uwtable "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: getlr:
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK-NEXT: [[BODY:\.LBB[0-9_]+]]:
; CHECK: mov x0, lr
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK: sub fp, sp, #16
; CHECK: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
; CHECK: b [[BODY]]
  %pc = call ptr @llvm.returnaddress(i32 0)
  ret ptr %pc
}

; CHECK: .xword grow-
; CHECK: .hword 31
; CHECK-NEXT: .word 16
; CHECK-NEXT: .word 8
; CHECK: .word [[RET]]-grow
