; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s

; A nil store before a cold call must fault with the return address saved.
; The signal handler overwrites ra to inject a panic.
target triple = "riscv64-rog-linux-gnu"
declare void @panic_index() noreturn cold

define rogcc void @store_then_index(ptr %p, i64 %index) uwtable "frame-pointer"="all" "rog-stack-check" gc "rog" {
; CHECK-LABEL: store_then_index:
; CHECK: sd ra,
; CHECK: sd {{[a-z0-9]+}}, 0(a0)
  store i64 1, ptr %p
  %ok = icmp ult i64 %index, 4
  br i1 %ok, label %done, label %panic
panic:
  call void @panic_index()
  unreachable
done:
  ret void
}
