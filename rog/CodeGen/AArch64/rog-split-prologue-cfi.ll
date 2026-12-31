; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -O3 -stop-before=aarch64-expand-rog-stack-check < %s | FileCheck %s --check-prefix=BEFORE
; RUN: llc -O3 -stop-after=aarch64-expand-rog-stack-check -verify-machineinstrs < %s | FileCheck %s --check-prefix=AFTER
; RUN: llc -O3 -aarch64-bcc-offset-bits=4 -verify-machineinstrs < %s | FileCheck %s --check-prefix=RELAX
; RUN: sed 's/uwtable/minsize optsize uwtable/' %s | llc -O3 -verify-machineinstrs | FileCheck %s --check-prefix=SYNC
; RUN: sed 's/uwtable/uwtable(sync)/' %s | llc -O3 -verify-machineinstrs | FileCheck %s --check-prefix=SYNC
; RUN: sed 's/uwtable//' %s | llc -O3 -verify-machineinstrs | FileCheck %s --check-prefix=SYNC
; RUN: llc -O3 -verify-machineinstrs -basic-block-sections=all < %s | FileCheck %s --check-prefix=SECTIONS

target triple = "aarch64-rog-linux-gnu"

declare i32 @personality(...)
declare rogcc void @fail() noreturn
declare rogcc void @recover()
declare void @normal_call()

; The prologue stays in one block through tail duplication and placement.
; BEFORE: bb.0.entry:
; BEFORE-NOT: frame-setup
; BEFORE: frame-setup ROG_STACK_CHECK 32
; BEFORE-NOT: bb.
; BEFORE: frame-setup STPXpre killed $x20, killed $x19
; BEFORE: frame-setup STPXi $fp, killed $lr, $sp, 2
; BEFORE-NOT: BLR
; AFTER: bb.0.entry:
; AFTER: Bcc 9, %bb.[[GROW:[0-9]+]]
; AFTER: bb.[[BODY:[0-9]+]].entry:
; AFTER: frame-setup STPXpre killed $x20, killed $x19
; AFTER: bb.[[GROW]]:
; AFTER: STPXpre $fp, $lr, $sp, -2
; AFTER: $fp = SUBXri $sp, 32, 0
; AFTER-NEXT: BL &rog_morestack_abi, implicit-def $lr, implicit $sp, implicit killed $fp
; AFTER-NEXT: {{.*}}LDPXpost $sp, 2
; AFTER: B %bb.[[BODY]]

; RELAX: cmp sp, x17
; RELAX-NEXT: b.hi [[BODY:\.LBB[0-9_]+]]
; RELAX-NEXT: b [[GROW:\.LBB[0-9_]+]]
; RELAX-NEXT: [[BODY]]:
; RELAX: [[GROW]]:
; RELAX: bl rog_morestack_abi

; With synchronous CFI the preceding call's spill rules are still active.
; SYNC: b.ls [[GROW:\.LBB[0-9_]+]]
; SYNC: .cfi_offset w19, -24
; SYNC: .cfi_offset w20, -32
; SYNC: [[GROW]]:
; SYNC: .cfi_same_value w19
; SYNC-NEXT: .cfi_same_value w20
; SYNC: stp fp, lr, [sp, #-16]!
; SYNC-NEXT: .cfi_def_cfa wsp, 16
; SYNC-NEXT: .cfi_offset w29, -16
; SYNC-NEXT: .cfi_offset w30, -8
; SYNC: sub fp, sp, #32
; SYNC: bl rog_morestack_abi

define rogcc void @split(i1 %cond) uwtable "rog-stack-check" "frame-pointer"="all" personality ptr @personality {
; CHECK-LABEL: split:
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK: [[BODY:\.LBB[0-9_]+]]:
; CHECK: stp x20, x19, [sp, #-32]!
; CHECK: stp fp, lr, [sp, #16]
; CHECK: .cfi_def_cfa w29, 16
; CHECK: .cfi_offset w19, -24
; CHECK: .cfi_offset w20, -32
; CHECK: .cfi_remember_state
; CHECK: bl normal_call
; CHECK: ret
; CHECK: .cfi_restore_state
; CHECK: bl fail
; CHECK: bl recover
; CHECK: [[GROW]]:
; CHECK: stp fp, lr, [sp, #-16]!
; CHECK-NEXT: .cfi_def_cfa wsp, 16
; CHECK-NEXT: .cfi_offset w29, -16
; CHECK-NEXT: .cfi_offset w30, -8
; CHECK: sub fp, sp, #32
; CHECK-NOT: .cfi_offset w19
; CHECK: bl rog_morestack_abi
; CHECK-NEXT: ldp fp, lr, [sp], #16
; CHECK-NEXT: .cfi_def_cfa wsp, 0
; CHECK: b [[BODY]]

; The growth block stays in the entry section. Later sections inherit both
; the frame record and the body spills.
; SECTIONS-LABEL: split:
; SECTIONS: b.ls [[GROW:\.LBB[0-9_]+]]
; SECTIONS-NOT: .cfi_endproc
; SECTIONS: [[GROW]]:
; SECTIONS: stp fp, lr, [sp, #-16]!
; SECTIONS-NEXT: .cfi_def_cfa wsp, 16
; SECTIONS-NEXT: .cfi_offset w29, -16
; SECTIONS-NEXT: .cfi_offset w30, -8
; SECTIONS: sub fp, sp, #32
; SECTIONS: bl rog_morestack_abi
; SECTIONS: .cfi_endproc
; SECTIONS-LABEL: split.__part.1:
; SECTIONS: .cfi_startproc
; SECTIONS: .cfi_def_cfa w29, 16
; SECTIONS-NEXT: .cfi_offset w30, -8
; SECTIONS-NEXT: .cfi_offset w29, -16
; SECTIONS: .cfi_offset w19, -24
; SECTIONS: .cfi_offset w20, -32
; SECTIONS: bl normal_call
entry:
  call void asm sideeffect "", "~{x19},~{x20}"()
  br i1 %cond, label %try, label %normal
normal:
  call void @normal_call()
  ret void
try:
  invoke rogcc void @fail() to label %dead unwind label %catch
dead:
  unreachable
catch:
  %lp = landingpad { ptr, i32 } cleanup
  call rogcc void @recover()
  ret void
}
