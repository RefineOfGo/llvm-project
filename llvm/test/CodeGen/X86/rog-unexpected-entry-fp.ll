; RUN: not --crash llc -mtriple=x86_64-linux-gnu < %s 2>&1 | FileCheck %s

; Swift async has a nonstandard frame record. An unexpected entry prologue
; must not silently select the frameless growth path.
; CHECK: LLVM ERROR: Unexpected ROG frame setup in unexpected_fp
declare void @use(ptr)
define swiftcc void @unexpected_fp(ptr swiftasync %ctx) uwtable "rog-stack-check" "frame-pointer"="all" {
  call void @use(ptr %ctx)
  ret void
}
