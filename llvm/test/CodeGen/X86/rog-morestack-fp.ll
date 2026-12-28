; RUN: llc -mtriple=x86_64-linux-gnu -verify-machineinstrs -verify-cfiinstrs < %s | FileCheck %s --check-prefixes=CHECK,SMALL
; RUN: llc -mtriple=x86_64-linux-gnu -verify-machineinstrs -verify-cfiinstrs -code-model=large < %s | FileCheck %s --check-prefixes=CHECK,LARGE

; Use a registered GC strategy so standalone llc emits the ROG entry map.
; Both stack arguments start above the saved frame pointer and return PC.
declare rogcc void @sink(i64)
define rogcc void @probe(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i64 %i) uwtable "rog-stack-check" "frame-pointer"="all" gc "statepoint-example" {
; CHECK-LABEL: probe:
; CHECK:       pushq %rbp
; CHECK-NEXT:  .cfi_def_cfa_offset 16
; CHECK-NEXT:  .cfi_offset %rbp, -16
; CHECK-NEXT:  movq %rsp, %rbp
; CHECK-NEXT:  .cfi_def_cfa_register %rbp
; CHECK-NEXT:  cmpq %fs:-16, %rsp
; CHECK-NEXT:  jbe [[GROW:.LBB[0-9_]+]]
; CHECK-NEXT:  [[BODY:.LBB[0-9_]+]]:
; CHECK-NEXT:  movq 24(%rbp), %rax
; CHECK:       popq %rbp
; CHECK:       retq
; CHECK:       [[GROW]]:
; CHECK-NEXT:  .cfi_def_cfa %rbp, 16
; CHECK-NEXT:  movq %rsp, %r11
; SMALL-NEXT:  callq rog_morestack_abi_fp
; LARGE-NEXT:  movq %r11, %xmm8
; LARGE-NEXT:  movabsq $rog_morestack_abi_fp_large, %r11
; LARGE-NEXT:  callq *%r11
; CHECK-NEXT:  [[PC:.Ltmp[0-9]+]]:
; CHECK-NEXT:  jmp [[BODY]]
  call rogcc void @sink(i64 %i)
  ret void
}

; Layout can put the slow block between a throwing call and its landing pad.
; The growth block and landing pad share the same RBP rule.
declare i32 @personality(...)
declare rogcc void @fail() noreturn
declare rogcc void @recover()
define rogcc void @test_eh() uwtable "rog-stack-check" "frame-pointer"="all" gc "statepoint-example" personality ptr @personality {
; CHECK-LABEL: test_eh:
; CHECK:       .cfi_def_cfa_register %rbp
; CHECK-NEXT:  cmpq %fs:-16, %rsp
; SMALL:       callq fail
; LARGE:       movabsq $fail
; CHECK:       rog_morestack_abi_fp
; CHECK-NOT:   popq %rbp
; CHECK-NOT:   .cfi_same_value %rbp
; SMALL:       callq recover
; LARGE:       movabsq $recover
entry:
  invoke rogcc void @fail() to label %dead unwind label %catch
dead:
  unreachable
catch:
  %lp = landingpad { ptr, i32 } cleanup
  call rogcc void @recover()
  ret void
}

; Check the full frame before allocating locals. RSP already includes the
; saved RBP, so the guard and the body must both subtract exactly 4096.
declare void @touch(ptr)
define rogcc void @big() uwtable "rog-stack-check" "frame-pointer"="all" gc "statepoint-example" {
; CHECK-LABEL: big:
; CHECK:       pushq %rbp
; CHECK:       movq %rsp, %rbp
; CHECK:       leaq -4096(%rsp), %r11
; CHECK-NEXT:  cmpq %fs:-16, %r11
; CHECK-NEXT:  jbe [[BIGGROW:.LBB[0-9_]+]]
; CHECK-NEXT:  [[BIGBODY:.LBB[0-9_]+]]:
; CHECK-NEXT:  subq $4096, %rsp
; CHECK:       [[BIGGROW]]:
; CHECK-NEXT:  .cfi_def_cfa %rbp, 16
; SMALL-NEXT:  callq rog_morestack_abi_fp
; LARGE-NEXT:  movq %r11, %xmm8
; LARGE-NEXT:  movabsq $rog_morestack_abi_fp_large, %r11
; LARGE-NEXT:  callq *%r11
; CHECK-NEXT:  .Ltmp{{[0-9]+}}:
; CHECK-NEXT:  jmp [[BIGBODY]]
  %buf = alloca [4096 x i8], align 16
  call void @touch(ptr %buf)
  ret void
}

; Without an entry link only the growth edge needs to save and restore RBP.
define rogcc void @frameless() uwtable "rog-stack-check" "frame-pointer"="none" gc "statepoint-example" {
; CHECK-LABEL: frameless:
; CHECK-NOT:   pushq %rbp
; CHECK:       cmpq %fs:-16, %rsp
; CHECK-NEXT:  jbe [[TEMP:.LBB[0-9_]+]]
; CHECK:       [[TEMP]]:
; CHECK-NEXT:  leaq -8(%rsp), %r11
; CHECK-NEXT:  pushq %rbp
; CHECK-NEXT:  .cfi_def_cfa_offset 16
; CHECK-NEXT:  .cfi_offset %rbp, -16
; CHECK-NEXT:  movq %rsp, %rbp
; CHECK:       rog_morestack_abi_fp
; CHECK:       popq %rbp
; CHECK-NEXT:  .cfi_def_cfa_offset 8
; CHECK-NEXT:  .cfi_same_value %rbp
  call void @touch(ptr null)
  ret void
}

; CHECK:       .section .llvm_stackmaps
; CHECK:       .short 7
; CHECK-NEXT:  .long 16
; CHECK-NEXT:  .long 16
; CHECK:       .long [[PC]]-probe
