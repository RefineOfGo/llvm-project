; RUN: split-file %s %t
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/preserve.ll 2>&1 | FileCheck %s --check-prefix=LAYOUT
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/swift.ll 2>&1 | FileCheck %s --check-prefix=LAYOUT

; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/vla.ll 2>&1 | FileCheck %s --check-prefix=FIXED
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu -mattr=+sve < %t/sve.ll 2>&1 | FileCheck %s --check-prefix=FIXED
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/pac.ll 2>&1 | FileCheck %s --check-prefix=PAC
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu -mattr=+reserve-x18 < %t/scs.ll 2>&1 | FileCheck %s --check-prefix=SCS
; RUN: sed 's/"rog-stack-check"//' %t/scs.ll | llc -mtriple=aarch64-rog-linux-gnu -mattr=+reserve-x18 -verify-machineinstrs | FileCheck %s --check-prefix=NOSPLIT
; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs < %t/align.ll | FileCheck %s --check-prefix=ALIGN

; FIXED: LLVM ERROR: AArch64 ROG stack checks require a fixed frame size
; PAC: LLVM ERROR: AArch64 ROG stack checks do not support signed return addresses
; SCS: LLVM ERROR: AArch64 ROG stack checks do not support shadow call stack in shadow
; NOSPLIT-LABEL: shadow:
; NOSPLIT: str lr, [x18], #8
; NOSPLIT: ldr lr, [x18, #-8]!
; LAYOUT: LLVM ERROR: AArch64 ROG requires FP/LR at the top of the frame

;--- preserve.ll
define preserve_mostcc void @preserve() uwtable "frame-pointer"="all" "rog-stack-check" {
  call void asm sideeffect "", "~{x19},~{x20}"()
  ret void
}

;--- swift.ll
; swifterror changes the save list even for rogcc.
define rogcc void @swift(ptr swifterror %err) uwtable "frame-pointer"="all" "rog-stack-check" {
  call void asm sideeffect "", "~{x19},~{x20}"()
  ret void
}

;--- vla.ll
declare void @use(ptr)
define rogcc void @vla(i64 %n) uwtable "frame-pointer"="all" "rog-stack-check" {
  %x = alloca i8, i64 %n, align 16
  call void @use(ptr %x)
  ret void
}

;--- sve.ll
declare void @use(ptr)
define rogcc void @scalable() uwtable "frame-pointer"="all" "rog-stack-check" {
  %x = alloca <vscale x 256 x i64>, align 16
  call void @use(ptr %x)
  ret void
}

;--- pac.ll
define rogcc void @signed() uwtable "frame-pointer"="all" "rog-stack-check" "sign-return-address"="all" {
  ret void
}

;--- scs.ll
declare void @work()
define rogcc void @shadow() uwtable shadowcallstack "frame-pointer"="all" "rog-stack-check" {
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
