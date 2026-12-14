; RUN: llc -rog-memops -O3 < %s | FileCheck %s --check-prefixes=CHECK,SLOT,OPT
; RUN: llc -rog-memops -code-model=large < %s | FileCheck %s --check-prefixes=CHECK,LARGE
; RUN: llc -rog-memops -O3 -code-model=large -relocation-model=pic < %s | FileCheck %s --check-prefixes=CHECK,LARGE,PIC
; RUN: llc -rog-memops -global-isel -global-isel-abort=1 < %s | FileCheck %s --check-prefixes=CHECK,SLOT
; RUN: llc < %s | FileCheck %s --check-prefix=OFF
; RUN: llc -rog-memops -mtriple=x86_64-unknown-freebsd < %s | FileCheck %s --check-prefix=OFF
; RUN: llc -rog-memops -mtriple=i386-unknown-linux-gnu < %s | FileCheck %s --check-prefix=OFF

target triple = "x86_64-unknown-linux-gnu"

declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1 immarg)
declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1 immarg)
declare i32 @memcmp(ptr, ptr, i64)
declare i32 @bcmp(ptr, ptr, i64)

; Address-taken references must keep pointing at libc for runtime fallback.
@fallback = global ptr @memcmp

define void @copy(ptr %d, ptr %s, i64 %n) "go-func" {
; CHECK-LABEL: copy:
; SLOT: {{callq|jmpq}} *rog_memcpy_slot(%rip)
; LARGE: rog_memcpy_slot
; PIC-SAME: @GOTOFF
; PIC-NEXT: jmpq *
; OFF-LABEL: copy:
; OFF-NOT: rog_
; OFF: memcpy
  tail call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 %n, i1 false)
  ret void
}

define void @move(ptr %d, ptr %s, i64 %n) {
; CHECK-LABEL: move:
; SLOT: {{callq|jmpq}} *rog_memmove_slot(%rip)
; LARGE: rog_memmove_slot
  tail call void @llvm.memmove.p0.p0.i64(ptr %d, ptr %s, i64 %n, i1 false)
  ret void
}

define i32 @compare(ptr %a, ptr %b, i64 %n) {
; CHECK-LABEL: compare:
; SLOT: {{callq|jmpq}} *rog_memcmp_slot(%rip)
; LARGE: rog_memcmp_slot
; OFF-LABEL: compare:
; OFF-NOT: rog_
; OFF: memcmp
  %r = tail call i32 @memcmp(ptr %a, ptr %b, i64 %n)
  ret i32 %r
}

define i32 @equal(ptr %a, ptr %b, i64 %n) {
; CHECK-LABEL: equal:
; SLOT: {{callq|jmpq}} *rog_bcmp_slot(%rip)
; LARGE: rog_bcmp_slot
  %r = call i32 @bcmp(ptr %a, ptr %b, i64 %n)
  ret i32 %r
}

define void @small_copy(ptr %d, ptr %s) {
; OPT-LABEL: small_copy:
; OPT-NOT: memcpy
; DIRECT: retq
  call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 8, i1 false)
  ret void
}

define i32 @indirect(ptr %a, ptr %b, i64 %n) {
; CHECK-LABEL: indirect:
; CHECK-NOT: rog_
; CHECK: {{callq|jmp}}{{.*}}*
  %fn = load ptr, ptr @fallback
  %r = tail call i32 %fn(ptr %a, ptr %b, i64 %n)
  ret i32 %r
}

; A call may reuse the same implementation for the whole loop.
define void @copy_loop(ptr %d, ptr %s, i64 %n) {
; OPT-LABEL: copy_loop:
; OPT: movq rog_memcpy_slot(%rip), [[FN:%r[a-z0-9]+]]
; OPT: .LBB{{[0-9]+}}_{{[0-9]+}}:
; OPT: callq *[[FN]]
; PIC-LABEL: copy_loop:
; PIC: movabsq $rog_memcpy_slot@GOTOFF, [[SLOT_OFFSET:%r[a-z0-9]+]]
; PIC: movq ({{%r[a-z0-9]+}},[[SLOT_OFFSET]]), [[FN:%r[a-z0-9]+]]
; PIC: .LBB{{[0-9]+}}_{{[0-9]+}}:
; PIC: callq *[[FN]]
entry:
  br label %body
body:
  %i = phi i64 [0, %entry], [%next, %body]
  %p = getelementptr i8, ptr %d, i64 %i
  call void @llvm.memcpy.p0.p0.i64(ptr %p, ptr %s, i64 %n, i1 false)
  %next = add i64 %i, 1
  %c = icmp eq i64 %next, 100
  br i1 %c, label %end, label %body
end:
  ret void
}

; CHECK-LABEL: fallback:
; CHECK: .quad memcmp

; Enable the same GOT policy as the Go backend.
!llvm.module.flags = !{!0}
!0 = !{i32 7, !"RtLibUseGOT", i32 1}
