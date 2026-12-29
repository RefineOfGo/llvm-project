// REQUIRES: aarch64
// RUN: llvm-mc -filetype=obj -triple=aarch64 %s -o %t.o
// RUN: ld.lld -shared -z now %t.o -o %t.so
// RUN: llvm-readelf -dr %t.so | FileCheck %s --check-prefix=DEFAULT
// RUN: ld.lld -shared -z lazy %t.o -o %t.so
// RUN: llvm-readelf -dr %t.so | FileCheck %s --check-prefix=DEFAULT

// DEFAULT: (PLTRELSZ) 24 (bytes)
// DEFAULT: Relocation section '.rela.dyn'
// DEFAULT: R_AARCH64_IRELATIVE
// DEFAULT: Relocation section '.rela.plt'
// DEFAULT: R_AARCH64_JUMP_SLOT {{.*}} external

/// Include the resolver in DT_JMPREL after the PLT slot it calls.
// RUN: ld.lld -shared -z now -z irelative-plt %t.o -o %t.so
// RUN: llvm-readelf -dr %t.so | FileCheck %s --check-prefixes=NOW,CHECK
// RUN: ld.lld -shared -z lazy -z irelative-plt %t.o -o %t.so
// RUN: llvm-readelf -dr %t.so | FileCheck %s --implicit-check-not=BIND_NOW

// NOW:        BIND_NOW
// CHECK:      (PLTRELSZ) 48 (bytes)
// CHECK:      Relocation section '.rela.plt'
// CHECK:      R_AARCH64_JUMP_SLOT {{.*}} external
// CHECK-NEXT: R_AARCH64_IRELATIVE

.type resolve, %gnu_indirect_function
resolve:
  b external

.globl caller
caller:
  b resolve
