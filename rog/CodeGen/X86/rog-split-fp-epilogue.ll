; RUN: llc -O3 -mtriple=x86_64-unknown-linux-gnu -verify-machineinstrs -verify-cfiinstrs < %s | FileCheck %s

; Reading the stack argument forces FP setup in the entry block. Only the
; local path needs the rest of the frame. Undo its allocation directly.
define i64 @split_fp_dead_flags(i64 %x, i64 %y, i64 %a2, i64 %a3, i64 %a4,
                                i64 %a5, i64 %stack_arg) #0 {
; CHECK-LABEL: split_fp_dead_flags:
; CHECK:       movq %rsp, %rbp
; CHECK:       cmpq $1, 16(%rbp)
; CHECK:       # %local
; CHECK:       pushq %rbx
; CHECK-NEXT:  subq $72, %rsp
; CHECK:       addq $72, %rsp
; CHECK-NEXT:  popq %rbx
; CHECK-NEXT:  .cfi_restore %rbx
; CHECK-NEXT:  popq %rbp
entry:
  %buf = alloca [8 x i64], align 16
  %exit = icmp eq i64 %stack_arg, 1
  br i1 %exit, label %early, label %local

early:
  ret i64 %x

local:
  call void asm sideeffect "", "~{rbx}"()
  store volatile i64 %y, ptr %buf
  %t = load volatile i64, ptr %buf
  %r = add i64 %x, %t
  ret i64 %r
}

; Both successors are shared with the clean path. The deferred epilogue
; runs between CMP and the conditional branch and must preserve EFLAGS.
define i64 @split_fp_live_flags(i64 %x, i64 %y, i64 %a2, i64 %a3, i64 %a4,
                                i64 %a5, i64 %stack_arg) #0 {
; CHECK-LABEL: split_fp_live_flags:
; CHECK:       # %local
; CHECK:       pushq %rbx
; CHECK-NEXT:  subq $72, %rsp
; CHECK:       cmpq $0, -80(%rbp)
; CHECK-NEXT:  leaq -8(%rbp), %rsp
; CHECK-NEXT:  popq %rbx
; CHECK-NEXT:  .cfi_restore %rbx
; CHECK-NEXT:  j{{e|ne}}
entry:
  %buf = alloca [8 x i64], align 16
  %free = icmp eq i64 %stack_arg, 1
  br i1 %free, label %clean, label %local

clean:
  %fast = icmp eq i64 %x, %y
  br i1 %fast, label %left, label %right

local:
  call void asm sideeffect "", "~{rbx}"()
  store volatile i64 %y, ptr %buf
  %t = load volatile i64, ptr %buf
  %slow = icmp eq i64 %t, 0
  br i1 %slow, label %left, label %right

left:
  call void asm sideeffect "# left", ""()
  ret i64 %x

right:
  call void asm sideeffect "# right", ""()
  ret i64 %y
}

attributes #0 = { noredzone uwtable "frame-pointer"="all" }
