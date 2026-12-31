; RUN: llc -verify-machineinstrs -relocation-model=static < %s | FileCheck %s --implicit-check-not=rog_stack_limit
; RUN: llc -verify-machineinstrs -relocation-model=pic < %s | FileCheck %s --implicit-check-not=rog_stack_limit

target triple = "aarch64-rog-linux-gnu"

declare void @use(ptr)

define void @check() "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: check:
; CHECK: mrs x17, TPIDR_EL0
; CHECK-NEXT: ldr x17, [x17, #16]
; CHECK: cmp sp, x17
  %frame = alloca [48 x i8], align 8
  call void @use(ptr %frame)
  ret void
}
