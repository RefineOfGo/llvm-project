; RUN: opt -passes=rog-gc-write-barrier-opt -debug-pass-manager -disable-output %s 2>&1 | FileCheck %s --check-prefix=ANALYSIS
; RUN: opt -passes=rog-gc-write-barrier-opt -verify-each -S %s | FileCheck %s

declare rogcc void @rog_write_barrier_1(i64)
declare rogcc void @rog_write_barrier_2(i64, i64)
declare rogcc void @rog_bulk_write_barrier(ptr, ptr, i64)
declare noalias ptr @rog_alloc(i64) allockind("alloc")

; ANALYSIS-NOT: MemorySSAAnalysis on no_candidates
; ANALYSIS-NOT: AAManager on no_candidates
; ANALYSIS: MemorySSAAnalysis on scalar_only
; ANALYSIS: MemorySSAAnalysis on bulk_only

define i64 @no_candidates(ptr %slot) "go-func" gc "rog" {
; CHECK-LABEL: define i64 @no_candidates(
; CHECK: %v = load i64, ptr %slot
; CHECK-NEXT: call rogcc void @rog_write_barrier_1(i64 %v)
; CHECK-NEXT: ret i64 %v
  %v = load i64, ptr %slot
  %f = freeze i64 %v
  call rogcc void @rog_write_barrier_1(i64 %f)
  ret i64 %f
}

define void @scalar_only(i64 %v) gc "rog" {
; CHECK-LABEL: define void @scalar_only(
; CHECK: call rogcc void @rog_write_barrier_1(i64 %v)
  call rogcc void @rog_write_barrier_2(i64 0, i64 %v)
  ret void
}

define void @bulk_only(ptr %src, i64 %n) gc "rog" {
; CHECK-LABEL: define void @bulk_only(
; CHECK: call rogcc void @rog_src_bulk_write_barrier(ptr %src, i64 %n)
  %p = call noalias ptr @rog_alloc(i64 %n)
  call rogcc void @rog_bulk_write_barrier(ptr %p, ptr %src, i64 %n)
  ret void
}
