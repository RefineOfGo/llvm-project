; RUN: llc -O3 -mtriple=x86_64-unknown-linux-gnu -verify-machineinstrs -verify-cfiinstrs < %s | FileCheck %s

declare void @use(ptr)

; Both paths reach the same return. Charging the full return frequency
; would pay for copies around a call on 99% of invocations. Keep x in
; the callee-saved register instead of routing it through RAX.
define i64 @rare_bypass(i64 %x, i64 %n) nounwind "frame-pointer"="all" {
; CHECK-LABEL: rare_bypass:
; CHECK-NOT:   movq %rdi, %rax
; CHECK:       movq %rdi, [[SAVED:%r(bx|1[2-5])]]
; CHECK:       testq %rsi, %rsi
; CHECK:       callq use
; CHECK:       movq [[SAVED]], %rax
entry:
  %slot = alloca i64
  %test = icmp eq i64 %n, 0
  br i1 %test, label %exit, label %slow, !prof !0

slow:
  call void @use(ptr %slot)
  br label %exit

exit:
  ret i64 %x
}

; Reversing the probabilities should still allow the common path to
; return without setting up the frame.
define i64 @common_bypass(i64 %x, i64 %n) nounwind "frame-pointer"="all" {
; CHECK-LABEL: common_bypass:
; CHECK-NOT:   pushq
; CHECK:       retq
; CHECK:       pushq
; CHECK:       callq use
entry:
  %slot = alloca i64
  %test = icmp eq i64 %n, 0
  br i1 %test, label %exit, label %slow, !prof !1

slow:
  call void @use(ptr %slot)
  br label %exit

exit:
  ret i64 %x
}

!0 = !{!"branch_weights", i32 1, i32 99}
!1 = !{!"branch_weights", i32 99, i32 1}
