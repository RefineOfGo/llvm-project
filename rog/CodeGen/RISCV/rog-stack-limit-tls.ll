; RUN: llc -verify-machineinstrs -relocation-model=static < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -relocation-model=pic < %s | FileCheck %s
; RUN: llc -verify-machineinstrs -O0 -filetype=obj < %s -o /dev/null
; RUN: llc -verify-machineinstrs -O3 -basic-block-sections=all -filetype=obj < %s -o /dev/null
; RUN: llc -verify-machineinstrs -relocation-model=pic -filetype=obj < %s | llvm-readobj -r - | FileCheck %s --check-prefix=RELOC --implicit-check-not=TLS --implicit-check-not=TPREL
; RUN: llc -verify-machineinstrs -mtriple=riscv64-unknown-linux-gnu < %s | FileCheck %s --check-prefix=PLAIN --implicit-check-not=rog_morestack_abi --implicit-check-not='0(tp)'

target triple = "riscv64-rog-linux-gnu"

declare void @use(ptr)

; The executable owns the slot, including for code built as PIC.
; RELOC: R_RISCV_CALL_PLT rog_morestack_abi
; PLAIN-LABEL: checked:
; PLAIN: call use

define void @checked() uwtable "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: checked:
; CHECK-NOT: addi sp
; CHECK: ld t0, 0(tp)
; CHECK-NEXT: bgeu t0, sp, [[GROW:.LBB[0-9_]+]]
; CHECK-NEXT: [[BODY:.LBB[0-9_]+]]:
; CHECK-NEXT: addi sp, sp, -64
; CHECK: call use
; CHECK: ret
; CHECK: [[GROW]]:
; CHECK-NEXT: .cfi_def_cfa sp, 0
; CHECK-NEXT: .cfi_restore ra
; CHECK-NEXT: .cfi_restore s0
; CHECK-NEXT: addi sp, sp, -16
; CHECK-NEXT: .cfi_def_cfa sp, 16
; CHECK-NEXT: sd s0, 0(sp)
; CHECK-NEXT: .cfi_offset s0, -16
; CHECK-NEXT: sd ra, 8(sp)
; CHECK-NEXT: .cfi_offset ra, -8
; CHECK-NEXT: addi s0, sp, -64
; CHECK-NEXT: call rog_morestack_abi
; CHECK-NEXT: ld s0, 0(sp)
; CHECK: ld ra, 8(sp)
; CHECK: addi sp, sp, 16
; CHECK-NEXT: .cfi_def_cfa sp, 0
; CHECK-NEXT: j [[BODY]]
  %frame = alloca [48 x i8], align 8
  call void @use(ptr %frame)
  ret void
}

define void @nosplit() "frame-pointer"="all" {
; CHECK-LABEL: nosplit:
; CHECK-NOT: 0(tp)
; CHECK: call use
  call void @use(ptr null)
  ret void
}

define void @leaf() "rog-stack-check" {
; CHECK-LABEL: leaf:
; CHECK-NOT: 0(tp)
; CHECK: ret
  ret void
}
