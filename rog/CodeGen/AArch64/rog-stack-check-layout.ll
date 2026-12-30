; RUN: split-file %s %t

; RUN: llc < %t/scs.ll -mtriple=aarch64-rog-linux-gnu -mattr=+reserve-x18 -verify-machineinstrs | FileCheck %s --check-prefix=NOSPLIT
; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs < %t/align.ll | FileCheck %s --check-prefix=ALIGN

; NOSPLIT-LABEL: shadow:
; NOSPLIT: str lr, [x18], #8
; NOSPLIT: ldr lr, [x18, #-8]!

;--- scs.ll
declare void @work()
define rogcc void @shadow() uwtable shadowcallstack "frame-pointer"="all" {
  call void @work()
  ret void
}

;--- align.ll
declare void @use(ptr)
define rogcc void @aligned() uwtable "frame-pointer"="all" "rog-stack-check" {
; A 4096-byte frame can require up to 4080 more bytes for alignment.
; ALIGN: sub x16, sp, #1, lsl #12
; ALIGN-NEXT: sub x16, x16, #4080
; ALIGN-NEXT: cmp x16, x17
  %x = alloca i8, align 4096
  call void @use(ptr %x)
  ret void
}
