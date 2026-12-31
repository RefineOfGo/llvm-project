; RUN: llc -O3 -relocation-model=pic < %s | FileCheck %s
;
; The stack check and the morestack block both enter the prologue. Duplicating
; it during block placement breaks CFIFixup's dominance assumption and makes
; the unwinder reuse the current LR at the second noreturn call.
;
; CHECK-LABEL: check:
; CHECK: .cfi_offset w30, -8
; CHECK-NOT: .cfi_same_value w30
; CHECK: bl fail
; CHECK-NOT: .cfi_same_value w30
; CHECK-NOT: .cfi_offset w30
; CHECK: bl fail
; CHECK: .cfi_same_value w30
; CHECK: bl rog_morestack_abi

target triple = "aarch64-rog-linux-gnu"
declare void @fail(i64, ptr) noreturn
define void @check(i64 %x, i64 %y) noreturn uwtable "rog-stack-check" "frame-pointer"="all" {
entry:
  %frame = alloca [48 x i8], align 8
  %test = icmp ugt i64 %x, %y
  br i1 %test, label %a, label %b
a:
  call void @fail(i64 %x, ptr %frame)
  unreachable
b:
  call void @fail(i64 %y, ptr %frame)
  unreachable
}
