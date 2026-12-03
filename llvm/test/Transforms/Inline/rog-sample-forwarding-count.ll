; RUN: opt -passes='require<profile-summary>,cgscc(inline)' -S < %s | FileCheck %s

declare i32 @target(i32)

define internal i32 @shim(i32 %x) #0 !prof !10 {
  %ret = call i32 @target(i32 %x), !prof !11
  ret i32 %ret
}

; The two sites may share samples. Inlining the first exhausts the shim's
; sampled entry count, but the second still has its own absolute count.
; CHECK-LABEL: define i32 @caller(
; CHECK: call i32 @target(i32 %x), !prof ![[FIRST:[0-9]+]]
; CHECK: call i32 @target(i32 %y), !prof ![[SECOND:[0-9]+]]
; CHECK-DAG: ![[FIRST]] = !{!"branch_weights", i32 96}
; CHECK-DAG: ![[SECOND]] = !{!"branch_weights", i32 16}
define i32 @caller(i32 %x, i32 %y) !prof !12 {
  %a = call i32 @shim(i32 %x), !prof !11
  %b = call i32 @shim(i32 %y), !prof !13
  %sum = add i32 %a, %b
  ret i32 %sum
}

attributes #0 = { "rog-pgo-forwarding-shim" }

!llvm.module.flags = !{!0}
!0 = !{i32 1, !"ProfileSummary", !1}
!1 = !{!2, !3, !4, !5, !6, !7, !16, !17, !18, !8}
!2 = !{!"ProfileFormat", !"SampleProfile"}
!3 = !{!"TotalCount", i64 112}
!4 = !{!"MaxCount", i64 96}
!5 = !{!"MaxInternalCount", i64 96}
!6 = !{!"MaxFunctionCount", i64 96}
!7 = !{!"NumCounts", i64 2}
!8 = !{!"DetailedSummary", !9}
!9 = !{!14, !15}
!10 = !{!"function_entry_count", i64 96}
!11 = !{!"branch_weights", i32 96}
!12 = !{!"function_entry_count", i64 112}
!13 = !{!"branch_weights", i32 16}
!14 = !{i32 990000, i64 16, i32 2}
!15 = !{i32 999999, i64 16, i32 2}
!16 = !{!"NumFunctions", i64 2}
!17 = !{!"IsPartialProfile", i64 0}
!18 = !{!"PartialProfileRatio", double 0.0}
