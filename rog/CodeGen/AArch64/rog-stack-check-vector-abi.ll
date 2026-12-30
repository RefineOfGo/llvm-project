; RUN: split-file %s %t
; RUN: llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme -verify-machineinstrs < %t/base.ll | FileCheck %s
; RUN: llc -mtriple=aarch64-rog-linux-gnu -mattr=+sve -verify-machineinstrs < %t/base.ll | FileCheck %s
; RUN: llc -mtriple=aarch64-rog-linux-gnu -mattr=+sme,+sve -verify-machineinstrs < %t/unchecked.ll -o /dev/null

;--- base.ll
; Enabling SVE on the target does not change the ABI of a fixed-width argument.
define rogcc <2 x i64> @fixed(<2 x i64> %a) "frame-pointer"="all" "rog-stack-check" {
; CHECK-LABEL: fixed:
; CHECK: bl rog_morestack_abi
  ret <2 x i64> %a
}

;--- unchecked.ll
; Functions without stack checks can use other calling interfaces.
define rogcc <vscale x 2 x i64> @scalable(<vscale x 2 x i64> %a) "frame-pointer"="all" {
  ret <vscale x 2 x i64> %a
}

define aarch64_vector_pcs void @vector() "frame-pointer"="all" {
  ret void
}

define preserve_allcc void @preserve_all() "frame-pointer"="all" {
  ret void
}

define rogcc void @streaming() "aarch64_pstate_sm_enabled" "frame-pointer"="all" {
  ret void
}

define rogcc void @shared() "aarch64_in_za" "frame-pointer"="all" {
  ret void
}
