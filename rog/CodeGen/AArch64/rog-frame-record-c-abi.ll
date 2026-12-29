; RUN: llc -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -mtriple=aarch64-unknown-linux-gnu < %s | FileCheck %s --check-prefix=LINUX

target triple = "aarch64-rog-linux-gnu"

define coldcc void @ordinary_cold() uwtable "frame-pointer"="all" {
; CHECK-LABEL: ordinary_cold:
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_def_cfa w29, 16
; LINUX-LABEL: ordinary_cold:
; LINUX: stp fp, lr, [sp, #-48]!
; LINUX: .cfi_def_cfa w29, 48
  call void asm sideeffect "", "~{x0},~{x1},~{x19},~{x20}"()
  ret void
}

define void @ordinary() "frame-pointer"="all" {
; The target also covers C ABI functions without a stack check.
; CHECK-LABEL: ordinary:
; CHECK: str x21, [sp, #-48]!
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_def_cfa w29, 16
; CHECK-NOT: rog_morestack_abi
; CHECK: ret
; LINUX-LABEL: ordinary:
; LINUX: stp fp, lr, [sp, #-48]!
; LINUX: str x21, [sp, #16]
; LINUX: .cfi_def_cfa w29, 48
  call void asm sideeffect "", "~{x19},~{x20},~{x21}"()
  ret void
}
