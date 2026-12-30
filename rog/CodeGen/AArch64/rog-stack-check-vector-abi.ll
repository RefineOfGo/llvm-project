; RUN: split-file %s %t
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu -mattr=+sve < %t/sve.ll 2>&1 | FileCheck %s --check-prefix=SVE
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/vector.ll 2>&1 | FileCheck %s --check-prefix=VECTOR
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu < %t/all.ll 2>&1 | FileCheck %s --check-prefix=ALL
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme < %t/streaming.ll 2>&1 | FileCheck %s --check-prefix=SM
; RUN: not --crash llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme < %t/shared.ll 2>&1 | FileCheck %s --check-prefix=ZA
; RUN: llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme -verify-machineinstrs < %t/base.ll | FileCheck %s
; RUN: llc -mtriple=aarch64-rog-linux-gnu -mattr=+sve -verify-machineinstrs < %t/base.ll | FileCheck %s
; RUN: cat %t/sve.ll %t/vector.ll %t/all.ll %t/streaming.ll %t/shared.ll | sed 's/"rog-stack-check"//g' | llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme,+sve -verify-machineinstrs -o /dev/null

; SVE: LLVM ERROR: AArch64 ROG stack checks do not support the vector register requirements of scalable
; VECTOR: LLVM ERROR: AArch64 ROG stack checks do not support the vector register requirements of vector
; ALL: LLVM ERROR: AArch64 ROG stack checks do not support the vector register requirements of preserve_all

; SM: LLVM ERROR: AArch64 ROG stack checks do not support SME calling interfaces in streaming
; ZA: LLVM ERROR: AArch64 ROG stack checks do not support SME calling interfaces in shared

;--- sve.ll
; No scalable stack slots. Restoring Q0 would truncate the incoming Z0.
define rogcc <vscale x 2 x i64> @scalable(<vscale x 2 x i64> %a) "frame-pointer"="all" "rog-stack-check" {
  ret <vscale x 2 x i64> %a
}

;--- vector.ll
; Both conventions require Q16 to survive even an otherwise empty function.
define aarch64_vector_pcs void @vector() "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- all.ll
define preserve_allcc void @preserve_all() "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- streaming.ll
define rogcc void @streaming() "aarch64_pstate_sm_enabled" "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- shared.ll
define rogcc void @shared() "aarch64_in_za" "frame-pointer"="all" "rog-stack-check" {
  ret void
}

;--- base.ll
; Enabling SVE on the target does not change the ABI of a fixed-width argument.
define rogcc <2 x i64> @fixed(<2 x i64> %a) "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: fixed:
; CHECK: bl rog_morestack_abi
  ret <2 x i64> %a
}
