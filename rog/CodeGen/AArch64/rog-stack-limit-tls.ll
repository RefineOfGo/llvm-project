; RUN: split-file %s %t
; RUN: cat %t/body.ll %t/initial.ll | llc -verify-machineinstrs | FileCheck %s --check-prefix=IE
; RUN: cat %t/body.ll %t/local.ll | llc -verify-machineinstrs | FileCheck %s --check-prefix=LE

; IE: :gottprel:rog_stack_limit
; LE: :tprel_hi12:rog_stack_limit

;--- body.ll
target triple = "aarch64-rog-linux-gnu"
define void @checked() "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- initial.ll
@rog_stack_limit = external thread_local(initialexec) global i64
;--- local.ll
@rog_stack_limit = external thread_local(localexec) global i64
