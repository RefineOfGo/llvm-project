## Raw binaries have no PT_TLS. Check both output format selectors and
## ensure that even a NOBITS reserve is absent from the link map.
# RUN: llvm-mc -filetype=obj -triple=x86_64 %s -o %t.x86.o
# RUN: ld.lld --oformat=binary %t.x86.o -o %t.x86 -Map=%t.map
# RUN: FileCheck %s --implicit-check-not=rog_tls_reserve < %t.map
# RUN: od -An -tx1 %t.x86 | FileCheck %s --check-prefix=X86
# RUN: llvm-mc -filetype=obj -triple=aarch64 %s -o %t.arm.o
# RUN: echo 'OUTPUT_FORMAT(binary) SECTIONS { .text : { *(.text) } }' > %t.ld
# RUN: ld.lld -T %t.ld %t.arm.o -o %t.arm -Map=%t.map
# RUN: FileCheck %s --implicit-check-not=rog_tls_reserve < %t.map
# RUN: od -An -tx1 %t.arm | FileCheck %s --check-prefix=ARM

# CHECK: .text
# X86: {{^ *c3$}}
# ARM: {{^ *c0 03 5f d6$}}

.globl _start
_start:
  ret
