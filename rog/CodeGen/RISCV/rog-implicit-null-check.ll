; RUN: llc -mtriple=riscv64-unknown-linux-gnu -mattr=+c -enable-implicit-null-checks -verify-machineinstrs < %s | FileCheck %s

declare void @panicNilDeref() cold noreturn

define void @store(ptr %p) {
; CHECK-LABEL: store:
; CHECK-NOT: beqz
; CHECK: sb {{.*}}, 999(a0){{.*}}on-fault:
  %nil = icmp eq ptr %p, null
  br i1 %nil, label %panic, label %write, !make.implicit !0
write:
  %dest = getelementptr i8, ptr %p, i64 999
  store i8 1, ptr %dest
  ret void
panic:
  call void @panicNilDeref()
  unreachable
}

define i64 @load(ptr %p) {
; CHECK-LABEL: load:
; CHECK-NOT: beqz
; CHECK: ld a0, 0(a0){{.*}}on-fault:
  %ok = icmp ne ptr %p, null
  br i1 %ok, label %read, label %panic, !make.implicit !0
read:
  %v = load i64, ptr %p
  ret i64 %v
panic:
  call void @panicNilDeref()
  unreachable
}

; CHECK: .section .llvm_faultmaps
!0 = !{}
