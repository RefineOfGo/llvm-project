; RUN: not --crash llc -mtriple=x86_64-linux-gnu < %s 2>&1 | FileCheck %s

; Swift async uses a tagged frame pointer and a nonstandard frame record.
; CHECK: LLVM ERROR: ROG stack checks do not support Swift async frames in unexpected_fp
declare void @use(ptr)
define swiftcc void @unexpected_fp(ptr swiftasync %ctx) uwtable "rog-stack-check" "frame-pointer"="all" {
  call void @use(ptr %ctx)
  ret void
}
