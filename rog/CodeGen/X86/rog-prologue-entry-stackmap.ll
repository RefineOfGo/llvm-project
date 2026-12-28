; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s --check-prefixes=CHECK,SMALL
; RUN: llc -O3 -verify-machineinstrs -code-model=large < %s | FileCheck %s --check-prefixes=CHECK,LARGE

; GC functions reuse the entry frame link when available. The entry
; record describes arguments above saved RBP and the return address. The
; caller is now visible through the ordinary FP chain.

target triple = "x86_64-unknown-linux-gnu"

declare rogcc void @bar()
declare void @use(ptr)
declare token @llvm.experimental.gc.statepoint.p0(i64, i32, ptr, i32, i32, ...)

; Seven arguments fit in GPRs. %a7, %s0 and %s1 occupy 24 stack bytes.
define rogcc ptr @grow_with_stack_args(
    ptr %a0, ptr %a1, ptr %a2, ptr %a3,
    ptr %a4, ptr %a5, ptr %a6, ptr %a7,
    ptr %s0, ptr %s1) #0 gc "statepoint-example" {
; CHECK-LABEL: grow_with_stack_args:
; CHECK:         movq %rsp, %rbp
; CHECK-NEXT:    .cfi_def_cfa_register %rbp
; CHECK-NEXT:    cmpq %fs:-16, %rsp
; CHECK-NEXT:    jbe [[GROW:.LBB[0-9_]+]]
; CHECK-NEXT:  [[BODY:.LBB[0-9_]+]]:
; CHECK-NEXT:    pushq %rbx
; CHECK:       [[GROW]]:
; CHECK-NEXT:    .cfi_def_cfa %rbp, 16
; CHECK-NEXT:    .cfi_same_value %rbx
; CHECK-NEXT:    leaq -40(%rsp), %r11
; SMALL:         callq rog_morestack_abi{{$}}
; LARGE:         movq %r11, %xmm8
; LARGE-NEXT:    movabsq $rog_morestack_abi_large, %r11
; LARGE-NEXT:    callq *%r11
; CHECK-NEXT:  .Ltmp[[PE:[0-9]+]]:
; CHECK-NEXT:    jmp [[BODY]]
entry:
  %object = alloca [2 x ptr], align 8, !rog.stackobj !0
  call void @use(ptr %object)
  call rogcc token (i64, i32, ptr, i32, i32, ...)
      @llvm.experimental.gc.statepoint.p0(
          i64 1, i32 0, ptr elementtype(void ()) @bar,
          i32 0, i32 0, i32 0, i32 0)
      [ "deopt"(ptr %s0) ]
  ret ptr %s1
}

; Register-only arguments still get a prologue-entry record -- with an empty
; set. Its presence is what tells the runtime "no stack arguments" without
; trusting toolchain provenance.
define rogcc ptr @grow_reg_only(ptr %a0, ptr %a1) #0 gc "statepoint-example" {
; CHECK-LABEL: grow_reg_only:
; SMALL:         callq rog_morestack_abi{{$}}
; LARGE:         movq %r11, %xmm8
; LARGE-NEXT:    movabsq $rog_morestack_abi_large, %r11
; LARGE-NEXT:    callq *%r11
; CHECK-NEXT:  .Ltmp[[PE2:[0-9]+]]:
entry:
  %object = alloca [2 x ptr], align 8, !rog.stackobj !0
  call void @use(ptr %object)
  call rogcc token (i64, i32, ptr, i32, i32, ...)
      @llvm.experimental.gc.statepoint.p0(
          i64 2, i32 0, ptr elementtype(void ()) @bar,
          i32 0, i32 0, i32 0, i32 0)
      [ "deopt"(ptr %a0) ]
  ret ptr %a1
}

; CHECK-LABEL: grow_no_gc:
; CHECK:         pushq %rbp
; CHECK:         movq %rsp, %rbp
; CHECK-NEXT:    .cfi_def_cfa_register %rbp
; CHECK-NEXT:    cmpq %fs:-16, %rsp
; CHECK:         leaq -8(%rsp), %r11
; SMALL:         callq rog_morestack_abi{{$}}
; LARGE:         movabsq $rog_morestack_abi_large, %r11

; Saving RBP as a callee-saved register does not establish an entry FP.
; CHECK-LABEL: grow_no_gc_frameless:
; CHECK-NOT:     pushq %rbp
; CHECK:         cmpq %fs:-16, %rsp
; CHECK-NEXT:    jbe [[SLOW:.LBB[0-9_]+]]
; CHECK:         pushq %rbp
; CHECK-NOT:     movq %rsp, %rbp
; CHECK:         popq %rbp
; CHECK:         [[SLOW]]:
; CHECK:         pushq %rbp
; CHECK:         movq %rsp, %rbp
; SMALL-NEXT:    callq rog_morestack_abi{{$}}
; LARGE:         movabsq $rog_morestack_abi_large, %r11
; LARGE-NEXT:    callq *%r11
; CHECK-NEXT:    popq %rbp
; CHECK-NEXT:    .cfi_def_cfa_offset 8
; CHECK-NEXT:    .cfi_restore %rbp

; The per-function compact blobs follow the function bodies. Version 0x55;
; the Direct arg-area slot is (kind 2, reserved 0, DWARF reg 7 = RSP,
; offset 16, size 24); the record at the morestack return point carries
; separate root/object indices followed by prologue flag 1. Body records
; select the nonempty function object set; entry records must select empty
; because RBP/RSP do not yet describe the body frame at rog_morestack_abi.
; CHECK:         .section .llvm_stackmaps,"ao",@progbits,grow_with_stack_args
; CHECK:         .byte 85
; CHECK:         .byte 3
; CHECK:         .byte 2
; CHECK-NEXT:    .byte 0
; CHECK-NEXT:    .short 7
; CHECK-NEXT:    .long 16
; CHECK-NEXT:    .long 24
; CHECK:         .long {{.*}}-grow_with_stack_args
; CHECK-NEXT:    .long {{[0-9]+}}
; CHECK-NEXT:    .long 1
; CHECK-NEXT:    .long 0
; CHECK:         .long .Ltmp[[PE]]-grow_with_stack_args
; CHECK-NEXT:    .long {{[0-9]+}}
; CHECK-NEXT:    .long 0
; CHECK-NEXT:    .long 1

; CHECK:         .section .llvm_stackmaps,"ao",@progbits,grow_reg_only
; CHECK:         .byte 85
; CHECK:         .long {{.*}}-grow_reg_only
; CHECK-NEXT:    .long {{[0-9]+}}
; CHECK-NEXT:    .long 1
; CHECK-NEXT:    .long 0
; CHECK:         .long .Ltmp[[PE2]]-grow_reg_only
; CHECK-NEXT:    .long {{[0-9]+}}
; CHECK-NEXT:    .long 0
; CHECK-NEXT:    .long 1
; CHECK-NOT:     .llvm_stackmaps,"ao",@progbits,grow_no_gc

; A stack-check function WITHOUT a GC strategy (the Rust runtime/std built
; by ROG's rustc) must get the check but NO stackmap blob: the GC never
; consumes records for such frames, and the blob's absolute function-address
; relocation breaks PIC dylib links (rust-lld rejects R_X86_64_64 against
; preemptible symbols when building libstd).
define rogcc ptr @grow_no_gc(ptr %a0, ptr %a1) #0 {
; The stackmap section check lives at the end of the file (after the last
; positive .llvm_stackmaps match): no blob may exist for this function.
entry:
  %mem = alloca [64 x i8]
  call void asm sideeffect "", "r"(ptr %mem)
  ret ptr null
}

define void @grow_no_gc_frameless(ptr %p) uwtable "rog-stack-check" "frame-pointer"="none" {
  call void asm sideeffect "", "~{rbp}"()
  call void @use(ptr %p)
  ret void
}

attributes #0 = { "rog-stack-check" "frame-pointer"="all" }

!0 = !{}

; Prologue exclusion also applies if an ID carries both the entry bit and
; the authoritative-object bit. Keep the Direct root, but select no objects.
; CHECK:         .section .llvm_stackmaps,"ao",@progbits,explicit_entry_id
; CHECK:         .byte 85
; CHECK:         .long {{.*}}-explicit_entry_id
; CHECK-NEXT:    .long 1
; CHECK-NEXT:    .long 0
; CHECK-NEXT:    .long 1

define void @explicit_entry_id() #1 {
entry:
  %object = alloca [2 x ptr], align 8, !rog.stackobj !0
  call void @use(ptr %object)
  call void (i64, i32, ...) @llvm.experimental.stackmap(
      i64 -4611686018427387904, i32 0, ptr %object, i64 16)
  ret void
}

declare void @llvm.experimental.stackmap(i64, i32, ...)
attributes #1 = { "frame-pointer"="all" }
