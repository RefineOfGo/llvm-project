; RUN: llc -verify-machineinstrs -O3 < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -mattr=+c,+relax -filetype=obj < %s -o /dev/null

; A bound method with a large value receiver probes its stack before it
; reads the receiver from the closure environment in t2.
target triple = "riscv64-rog-linux-gnu"

declare void @use(ptr, ptr)

define rogcc void @large_nest(ptr nest %ctx) uwtable "frame-pointer"="all" "rog-stack-check" "probe-stack"="inline-asm" gc "rog" {
; CHECK-LABEL: large_nest:
; CHECK: ld t0, 0(tp)
; CHECK: bgeu t0, t1, [[GROW:.LBB[0-9_]+]]
; CHECK: lui t0, 1
; CHECK: sub sp, sp, t0
; CHECK-NEXT: sd zero, 0(sp)
; CHECK-NEXT: bne sp, t1,
; CHECK: addi a1, t2, 8
; CHECK: call use
; CHECK: [[GROW]]:
; CHECK: call rog_morestack_abi
  %slot = alloca [102408 x i8], align 64
  %receiver = getelementptr i8, ptr %ctx, i64 8
  call void @use(ptr %slot, ptr %receiver)
  ret void
}
