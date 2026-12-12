; RUN: llc -O3 -mtriple=x86_64-unknown-linux-gnu -verify-machineinstrs -verify-cfiinstrs < %s | FileCheck %s

declare rogcc void @bar(ptr)

; CSR pre-splitting keeps the early return free of saves. Register pressure
; across the call in %rare then evicts the remainder holding %n. Allow it
; to split around the call so the common loop path needs no stack reloads.
define rogcc i64 @csr_remainder(ptr %p, i64 %n, i64 %a) "frame-pointer"="all" {
; CHECK-LABEL: csr_remainder:
; CHECK-NOT:   pushq
; CHECK:       retq
; CHECK:       # %latch
; CHECK-NOT:   Reload
; CHECK:       # %loop
; CHECK-NOT:   Reload
; CHECK:       # %rare
entry:
  %early = icmp eq i64 %n, 0
  br i1 %early, label %exit, label %loop, !prof !0

exit:
  ret i64 0

loop:
  %idx = phi i64 [ 0, %entry ], [ %next, %latch ]
  %acc = phi i64 [ 0, %entry ], [ %res, %latch ]
  %addr = getelementptr i64, ptr %p, i64 %idx
  %val = load i64, ptr %addr
  %sum = add i64 %val, %acc
  %x = mul i64 %sum, %a
  %cold = icmp eq i64 %idx, 10
  br i1 %cold, label %rare, label %latch

rare:
  call rogcc void @bar(ptr %p)
  br label %latch

latch:
  %res = add i64 %x, %idx
  %next = add i64 %idx, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %end, label %loop

end:
  ret i64 %res
}

!0 = !{!"branch_weights", i32 9, i32 1}
