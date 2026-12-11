; RUN: llc -mtriple=x86_64-unknown-linux-gnu -O3 -verify-machineinstrs < %s | FileCheck %s --check-prefix=CHECK
; RUN: llc -mtriple=x86_64-unknown-linux-gnu -O3 -mattr=+slow-incdec -verify-machineinstrs < %s | FileCheck %s --check-prefix=SLOW

; DEC64r (or ADD64ri32 -1 under +slow-incdec) + CMP64ri32 %x, 2 + JL/JGE
; (x < 2 <=> x <= 1, x >= 2 <=> x > 1) should reuse DEC/ADD's ZF/SF/OF.
define i64 @dec_cmp2_sge(i64 %x, ptr %out) {
; CHECK-LABEL: dec_cmp2_sge:
; CHECK:       decq %rdi
; CHECK-NEXT:  movq %rdi, (%rsi)
; CHECK-NOT:   cmpq $2,
; CHECK-NEXT:  jle
; SLOW-LABEL: dec_cmp2_sge:
; SLOW:        addq $-1, %rdi
; SLOW-NEXT:   movq %rdi, (%rsi)
; SLOW-NOT:    cmpq $2,
; SLOW-NEXT:   jle
entry:
  %dec = add i64 %x, -1
  store i64 %dec, ptr %out
  %cmp = icmp sge i64 %x, 2
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %dec

no:
  ret i64 0
}

; Countdown loop matching Go's `strings.Trim` (`trimRightByte`) with pseudoprobe in latch:
; DEC64r + CMP64ri32 %len, 2 + JGE should collapse to decq %len + jg (no cmpq $2, no leaq -1).
define i64 @countdown_trim_right(ptr %p, i64 %n, i8 %c) {
; CHECK-LABEL: countdown_trim_right:
; CHECK:       cmpb
; CHECK-NEXT:  jne
; CHECK:       decq %rsi
; CHECK-NEXT:  jg
; CHECK-NOT:   cmpq $2,
entry:
  %empty = icmp sle i64 %n, 0
  br i1 %empty, label %ret_zero, label %loop

loop:
  %len = phi i64 [ %n, %entry ], [ %next, %latch ]
  %next = add nsw i64 %len, -1
  %gep = getelementptr inbounds i8, ptr %p, i64 %next
  %b = load i8, ptr %gep, align 1
  %eq = icmp eq i8 %b, %c
  br i1 %eq, label %latch, label %exit

latch:
  call void @llvm.pseudoprobe(i64 12345, i64 2, i32 0, i64 -1)
  %more = icmp sgt i64 %len, 1
  br i1 %more, label %loop, label %ret_zero

ret_zero:
  ret i64 0

exit:
  ret i64 %len
}

declare void @llvm.pseudoprobe(i64, i64, i32, i64)

; INC64r + signed comparison against -2 (x > -2  <=>  x >= -1) should reuse INC's ZF/SF/OF.
define i64 @inc_cmp_neg2_sgt(i64 %x, ptr %out) {
; CHECK-LABEL: inc_cmp_neg2_sgt:
; CHECK:       incq %rdi
; CHECK-NEXT:  movq %rdi, (%rsi)
; CHECK-NOT:   cmpq
; CHECK-NEXT:  jl
entry:
  %inc = add i64 %x, 1
  store i64 %inc, ptr %out
  %cmp = icmp sgt i64 %x, -2
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %inc

no:
  ret i64 0
}

; ADD64ri32 %x, -3 + CMP64ri32 %x, 4 + JL/JGE (x < 4 <=> x <= 3) should reuse ADD's ZF/SF/OF.
define i64 @add_neg3_cmp4_sge(i64 %x, ptr %out) {
; CHECK-LABEL: add_neg3_cmp4_sge:
; CHECK:       addq $-3, %rdi
; CHECK-NEXT:  movq %rdi, (%rsi)
; CHECK-NOT:   cmpq $4,
; CHECK-NEXT:  jle
entry:
  %sub = add i64 %x, -3
  store i64 %sub, ptr %out
  %cmp = icmp sge i64 %x, 4
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %sub

no:
  ret i64 0
}

; DEC64r + CMP64ri32 %x, 1 + JE/JNE (ImmDelta == 0) should reuse DEC's ZF.
define i64 @dec_cmp1_eq(i64 %x, ptr %out) {
; CHECK-LABEL: dec_cmp1_eq:
; CHECK:       decq %rdi
; CHECK-NEXT:  movq %rdi, (%rsi)
; CHECK-NOT:   cmpq $1,
; CHECK-NEXT:  jne
entry:
  %dec = add i64 %x, -1
  store i64 %dec, ptr %out
  %cmp = icmp eq i64 %x, 1
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %dec

no:
  ret i64 42
}

; Negative test: unsigned comparison (uge -> JB/JAE) reads CF, which DEC does NOT set.
; Must NOT eliminate cmpq $2.
define i64 @dec_cmp2_uge_must_keep_cmp(i64 %x, ptr %out) {
; CHECK-LABEL: dec_cmp2_uge_must_keep_cmp:
; CHECK:       cmpq $2, %rdi
; CHECK-NEXT:  jb
entry:
  %dec = add i64 %x, -1
  store i64 %dec, ptr %out
  %cmp = icmp uge i64 %x, 2
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %dec

no:
  ret i64 0
}

; Negative test: unsigned comparison (ugt -> JBE/JA) reads CF, which DEC does NOT set.
; Must NOT eliminate cmpq.
define i64 @dec_cmp1_ugt_must_keep_cmp(i64 %x, ptr %out) {
; CHECK-LABEL: dec_cmp1_ugt_must_keep_cmp:
; CHECK:       cmpq $2, %rdi
; CHECK-NEXT:  jb
entry:
  %dec = add i64 %x, -1
  store i64 %dec, ptr %out
  %cmp = icmp ugt i64 %x, 1
  br i1 %cmp, label %yes, label %no

yes:
  ret i64 %dec

no:
  ret i64 0
}
