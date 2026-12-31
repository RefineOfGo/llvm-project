# RUN: llvm-mc -filetype=obj -triple=aarch64 %s -o %t.o
# RUN: ld.lld %t.o -o %t
# RUN: llvm-readelf -Sl %t | FileCheck %s
# RUN: ld.lld -pie --gc-sections %t.o -o %t.pie
# RUN: llvm-readelf -Sl %t.pie | FileCheck %s
# RUN: ld.lld -shared %t.o -o %t.so
# RUN: llvm-readelf -S %t.so | FileCheck %s --check-prefix=MODULE
# RUN: ld.lld -r %t.o -o %t.rel
# RUN: llvm-readelf -S %t.rel | FileCheck %s --check-prefix=MODULE

## TP+16 must be the first byte of PT_TLS even with 64-byte TLS alignment.
# CHECK: .rog_tls_reserve PROGBITS [[START:[0-9a-f]+[159d]0]] {{[0-9a-f]+}} 000010 00 WAT
# CHECK-NEXT: .tdata PROGBITS
# CHECK-NEXT: .tbss NOBITS
# CHECK: TLS {{0x[0-9a-f]+}} 0x[[START]] 0x[[START]] 0x000038 0x000040 R 0x40

# MODULE-NOT: .rog_tls_reserve
# MODULE: .tdata
# MODULE-NOT: .rog_tls_reserve

.globl _start
_start:
  ret

.section .tdata.x,"awTR",@progbits
.p2align 6
.quad 123
.section .tbss.x,"awTR",@nobits
.zero 8
