; RUN: llc -mtriple=x86_64-linux-gnu -verify-machineinstrs < %s | FileCheck %s --check-prefixes=CHECK,SMALL
; RUN: llc -mtriple=x86_64-linux-gnu -verify-machineinstrs -code-model=large < %s | FileCheck %s --check-prefixes=CHECK,LARGE

; Use a registered GC strategy so standalone llc emits the ROG entry map.
; Both stack arguments start above the saved frame pointer and return PC.
declare rogcc void @sink(i64)
define rogcc void @probe(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i64 %i) uwtable "rog-stack-check" "frame-pointer"="all" gc "statepoint-example" {
; CHECK-LABEL: probe:
; CHECK-NOT:   pushq
; CHECK:       cmpq %fs:-16, %rsp
; CHECK-NEXT:  jbe [[GROW:.LBB[0-9_]+]]
; CHECK-NEXT:  [[BODY:.LBB[0-9_]+]]:
; CHECK:       retq
; CHECK:       [[GROW]]:
; CHECK:       leaq -8(%rsp), %r11
; CHECK-NEXT:  pushq %rbp
; CHECK-NEXT:  .cfi_def_cfa_offset 16
; CHECK-NEXT:  .cfi_offset %rbp, -16
; CHECK-NEXT:  movq %rsp, %rbp
; SMALL-NEXT:  callq rog_morestack_abi_fp
; LARGE-NEXT:  movq %r11, %xmm8
; LARGE-NEXT:  movabsq $rog_morestack_abi_fp_large, %r11
; LARGE-NEXT:  callq *%r11
; CHECK-NEXT:  [[PC:.Ltmp[0-9]+]]:
; CHECK-NEXT:  popq %rbp
; CHECK-NEXT:  .cfi_def_cfa_offset 8
; CHECK-NEXT:  .cfi_same_value %rbp
; CHECK-NEXT:  jmp [[BODY]]
  call rogcc void @sink(i64 %i)
  ret void
}

; Layout can put the slow block between a throwing call and its landing pad.
; The landing pad needs the body RBP rule, not the restored entry rule.
declare i32 @personality(...)
declare rogcc void @fail() noreturn
declare rogcc void @recover()
define rogcc void @test_eh() uwtable "rog-stack-check" "frame-pointer"="all" gc "statepoint-example" personality ptr @personality {
; CHECK-LABEL: test_eh:
; SMALL:       callq fail
; LARGE:       movabsq $fail
; CHECK:       rog_morestack_abi_fp
; CHECK:       popq %rbp
; CHECK:       .cfi_same_value %rbp
; CHECK:       .cfi_def_cfa %rbp, 16
; CHECK-NEXT:  .cfi_offset %rbp, -16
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
; CHECK:       .section .llvm_stackmaps
; CHECK:       .short 7
; CHECK-NEXT:  .long 16
; CHECK-NEXT:  .long 16
; CHECK:       .long [[PC]]-probe
