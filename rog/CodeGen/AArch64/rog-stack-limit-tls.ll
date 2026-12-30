; RUN: split-file %s %t
; RUN: cat %t/body.ll %t/definition.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=DEF
; RUN: cat %t/body.ll %t/weak.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=DEF
; RUN: cat %t/body.ll %t/type.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=TYPE
; RUN: cat %t/body.ll %t/plain.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=MODEL
; RUN: cat %t/body.ll %t/dynamic.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=MODEL
; RUN: cat %t/body.ll %t/function.ll | not --crash llc 2>&1 | FileCheck %s --check-prefix=KIND
; RUN: cat %t/body.ll %t/initial.ll | llc -verify-machineinstrs | FileCheck %s --check-prefix=IE
; RUN: cat %t/body.ll %t/local.ll | llc -verify-machineinstrs | FileCheck %s --check-prefix=LE

; DEF: LLVM ERROR: rog_stack_limit must be a strong external declaration
; TYPE: LLVM ERROR: rog_stack_limit must have type i64
; MODEL: LLVM ERROR: rog_stack_limit requires initialexec or localexec TLS
; KIND: LLVM ERROR: rog_stack_limit must be a global variable
; IE: :gottprel:rog_stack_limit
; LE: :tprel_hi12:rog_stack_limit

;--- body.ll
target triple = "aarch64-rog-linux-gnu"
define void @checked() "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- definition.ll
@rog_stack_limit = thread_local(initialexec) global i64 0
;--- weak.ll
@rog_stack_limit = extern_weak thread_local(initialexec) global i64
;--- type.ll
@rog_stack_limit = external thread_local(initialexec) global i32
;--- plain.ll
@rog_stack_limit = external global i64
;--- dynamic.ll
@rog_stack_limit = external thread_local(localdynamic) global i64
;--- function.ll
declare void @rog_stack_limit()
;--- initial.ll
@rog_stack_limit = external thread_local(initialexec) global i64
;--- local.ll
@rog_stack_limit = external thread_local(localexec) global i64
