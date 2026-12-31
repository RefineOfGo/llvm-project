; RUN: llc -verify-machineinstrs -O3 < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -mattr=+c,+relax -filetype=obj < %s -o /dev/null

target triple = "riscv64-rog-linux-gnu"

declare void @use(ptr)

define void @large() "rog-stack-check" {
; CHECK-LABEL: large:
; CHECK: ld t0, 0(tp)
; CHECK-NEXT: lui t1, 1
; CHECK-NEXT: addi t1, t1, 32
; CHECK-NEXT: sub t1, sp, t1
; CHECK-NEXT: bgeu t0, t1, [[GROW:.LBB[0-9_]+]]
; CHECK: [[GROW]]:
; CHECK: mv s0, t1
; CHECK-NEXT: call rog_morestack_abi
  %slot = alloca [4096 x i8], align 16
  call void @use(ptr %slot)
  ret void
}

define void @aligned() "rog-stack-check" {
; CHECK-LABEL: aligned:
; CHECK: ld t0, 0(tp)
; CHECK-NEXT: addi t1, sp, -1136
; CHECK-NEXT: bgeu t0, t1,
  %slot = alloca [960 x i8], align 64
  call void @use(ptr %slot)
  ret void
}

; The growth block is outside the conditional branch range.
define void @far() "rog-stack-check" "frame-pointer"="all" {
; CHECK-LABEL: far:
; CHECK: ld t0, 0(tp)
; CHECK-NEXT: bltu t0, sp,
; CHECK: j
; CHECK: call rog_morestack_abi
  call void asm sideeffect ".space 8192", "~{memory}"()
  ret void
}

; At the return PC the ninth argument is above the saved s0/ra pair.
define rogcc i64 @arg9(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i64 %i) uwtable "frame-pointer"="all" "rog-stack-check" gc "rog" {
; CHECK-LABEL: arg9:
; CHECK: sd s1, 56(sp)
; CHECK: addi s0, sp, 80
; CHECK: call rog_morestack_abi
; CHECK-NEXT: [[RET:.Ltmp[0-9]+]]:
; CHECK-NEXT: ld s0, 0(sp)
; CHECK: .section .llvm_stackmaps
; The CSR range includes s1 at s0-24 despite the SP-relative store.
; CHECK: .quad arg9-
; CHECK-NEXT: .quad 80
; CHECK-NEXT: .word 4294967272
; CHECK-NEXT: .word 0
; CHECK: .half 2
; CHECK-NEXT: .word 16
; CHECK-NEXT: .word 8
; CHECK: .word [[RET]]-arg9
  %slot = alloca [48 x i8], align 8
  call void @use(ptr %slot)
  ret i64 %i
}

declare void @llvm.experimental.stackmap(i64, i32, ...)

; Precise local roots and prologue maps share the same compact stackmap.
; The direct location is SP-relative (RISC-V DWARF register 2).
define rogcc void @local_root() "frame-pointer"="all" "rog-stack-check" gc "rog" {
; CHECK: .quad local_root-
; CHECK: .half 2
; CHECK-NEXT: .word 8
; CHECK-NEXT: .word 8
  %local = alloca i64, align 8
  call void (i64, i32, ...) @llvm.experimental.stackmap(i64 -9223372036854775808, i32 0, ptr %local, i64 8)
  ret void
}
