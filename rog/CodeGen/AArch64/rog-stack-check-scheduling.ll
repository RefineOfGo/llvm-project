; RUN: llc -O3 -verify-machineinstrs -stop-after=postmisched < %s | FileCheck %s --check-prefix=MIR
; RUN: llc -O3 -verify-machineinstrs < %s | FileCheck %s
; RUN: llc -mattr=+harden-sls-blr -verify-machineinstrs < %s | FileCheck %s --check-prefix=SLS
; RUN: sed 's/"rog-stack-check"//' %s | llc -mattr=+harden-sls-blr -verify-machineinstrs -o /dev/null

target triple = "aarch64-rog-linux-gnu"

; Keep all eight argument registers live so the products need temporaries
; such as d16 and d17, which morestack may clobber on the growth edge.
define rogcc double @calc(double %a, double %b, double %c, double %d,
                          double %e, double %f, double %g, double %h)
    uwtable "frame-pointer"="all" "rog-stack-check" gc "rog" {
; MIR-LABEL: bb.0
; MIR-NOT: FMULDrr
; MIR: ROG_STACK_CHECK
; MIR-COUNT-2: FMULDrr
; CHECK-LABEL: calc:
; CHECK-NOT: fmul
; CHECK: b.ls [[GROW:\.LBB[0-9_]+]]
; CHECK-COUNT-2: fmul
; CHECK: fdiv
; CHECK: [[GROW]]:
; CHECK: bl rog_morestack_abi
; SLS: bl rog_morestack_abi
  %p = fmul double %a, %b
  %q = fmul double %c, %d
  %v = fdiv double %p, %q
  %r = fadd double %v, %b
  %t = fadd double %r, %a
  %u = fadd double %t, %c
  %w = fadd double %u, %d
  %x = fadd double %w, %e
  %y = fadd double %x, %f
  %z = fadd double %y, %g
  %result = fadd double %z, %h
  ret double %result
}
