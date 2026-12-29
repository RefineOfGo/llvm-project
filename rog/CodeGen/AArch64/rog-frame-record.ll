; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -O3 -verify-machineinstrs -basic-block-sections=all -filetype=obj < %s -o /dev/null
; ROG uses the Darwin save order on Linux for both normal and cold functions.

target triple = "aarch64-rog-linux-gnu"

define rogcc void @nosplit() uwtable "frame-pointer"="all" {
; CHECK-LABEL: nosplit:
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_def_cfa w29, 16
; CHECK: .cfi_offset w30, -8
; CHECK: .cfi_offset w29, -16
  call void asm sideeffect "", "~{x19},~{x20},~{d8},~{d9}"()
  call void (i64, i32, ...) @llvm.experimental.stackmap(i64 0, i32 0)
  ret void
}

define rog_coldcc void @cold() uwtable "frame-pointer"="all" {
; CHECK-LABEL: cold:
; CHECK: stp fp, lr, [sp, #32]
; CHECK: .cfi_def_cfa w29, 16
; CHECK: .cfi_offset w30, -8
; CHECK: .cfi_offset w29, -16
  call void asm sideeffect "", "~{x0},~{x1},~{x19},~{x20}"()
  ret void
}

define void @managed() uwtable "frame-pointer"="all" gc "rog" {
; CHECK-LABEL: managed:
; CHECK: stp fp, lr, [sp, #16]
; CHECK: .cfi_def_cfa w29, 16
; CHECK: .cfi_offset w30, -8
; CHECK: .cfi_offset w29, -16
  call void asm sideeffect "", "~{x19},~{x20}"()
  ret void
}
declare void @llvm.experimental.stackmap(i64, i32, ...)

; A precise direct slot uses the AArch64 DWARF frame register. The high
; stackmap ID bit marks a precise record and the constant gives its size.
define rogcc void @local_root() "frame-pointer"="all" gc "rog" {
; CHECK-LABEL: local_root:
; CHECK: .cfi_def_cfa w29, 16
  %local = alloca i64, align 8
  call void (i64, i32, ...) @llvm.experimental.stackmap(i64 -9223372036854775808, i32 0, ptr %local, i64 8)
  ret void
}

; The save window must include the D and X registers below FP, even
; when the nearest base for those slots would normally be SP.
; CHECK: .xword nosplit-
; CHECK-NEXT: .xword 48
; CHECK-NEXT: .word 4294967264
; CHECK-NEXT: .word 16

; CHECK: .xword local_root-
; CHECK: .hword 29
; CHECK-NEXT: .word 4294967288
; CHECK-NEXT: .word 8
