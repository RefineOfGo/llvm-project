; RUN: llc -verify-machineinstrs -O3 < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -mattr=+c,+relax -filetype=obj < %s -o /dev/null

target triple = "riscv64-rog-linux-gnu"

declare void @fail() noreturn

; A noreturn body leaves its spill rules in effect. At the growth call the
; only frame is the 16-byte entry record. Any inherited s1 or s11 spill would
; point outside that frame and invalidate the GC's guarded unwind.
define void @check() noreturn uwtable "rog-stack-check" "frame-pointer"="all" {
; CHECK-LABEL: check:
; CHECK: bgeu t0, sp, [[GROW:.LBB[0-9_]+]]
; CHECK: .cfi_offset s1, -24
; CHECK: .cfi_offset s11, -32
; CHECK: call fail
; CHECK: [[GROW]]:
; CHECK: .cfi_def_cfa sp, 0
; CHECK-DAG: .cfi_restore s1{{$}}
; CHECK-DAG: .cfi_restore s11
; CHECK: addi sp, sp, -16
; CHECK: .cfi_def_cfa sp, 16
; CHECK: .cfi_offset s0, -16
; CHECK: .cfi_offset ra, -8
; CHECK: call rog_morestack_abi
  call void asm sideeffect "", "~{s1},~{s11}"()
  call void @fail()
  unreachable
}
