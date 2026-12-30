; RUN: llc -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -relocation-model=pic -filetype=obj < %s | llvm-readobj --symbols - | FileCheck %s --check-prefix=TLS
;
; RUN: llc -relocation-model=pic -filetype=obj < %s | llvm-readobj --relocations - | FileCheck %s --check-prefix=CALL
; CALL: R_AARCH64_CALL26 rog_morestack_abi
;
; A plugin must reference the runtime's TLS slot without defining its own.
; TLS: Name: rog_stack_limit
; TLS: Binding: Global
; TLS-NEXT: Type: TLS
; TLS: Section: Undefined

target triple = "aarch64-rog-linux-gnu"

define void @checked() uwtable "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: checked:
; CHECK-NOT: stp
; CHECK: cmp sp, x17
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK: str x21, [sp, #-48]!
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_def_cfa w29, 16
; CHECK: .cfi_offset w21, -48
; CHECK: ldr x21, [sp], #48
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK-NEXT: .cfi_def_cfa wsp, 16
; CHECK-NEXT: .cfi_offset w29, -16
; CHECK-NEXT: .cfi_offset w30, -8
; CHECK: sub fp, sp, #32
; CHECK: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
  call void asm sideeffect "", "~{x19},~{x20},~{x21}"()
  ret void
}
