; RUN: llc -mtriple=x86_64-linux-gnu -verify-machineinstrs -filetype=obj < %s -o %t.x86
; RUN: llvm-dwarfdump --name=local %t.x86 | FileCheck %s
; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs -filetype=obj < %s -o %t.arm
; RUN: llvm-dwarfdump --name=local %t.arm | FileCheck %s

; The incoming pieces must cover the prologue up to the next location.
; CHECK: DW_TAG_formal_parameter
; CHECK: DW_AT_location
; CHECK-NEXT: [0x0000000000000000, [[END:0x[0-9a-f]+]]): DW_OP_reg0 {{.*}}, DW_OP_piece 0x8, DW_OP_reg{{[0-9]+}} {{.*}}, DW_OP_piece 0x8
; CHECK-NEXT: {{\[}}[[END]],

declare rogcc void @checkpoint()

define rogcc i64 @inspect(i64 %a, i64 %b) "rog-stack-check" "frame-pointer"="all" !dbg !4 {
entry:
  #dbg_value(i64 %a, !7, !DIExpression(DW_OP_LLVM_fragment, 0, 64), !8)
  #dbg_value(i64 %b, !7, !DIExpression(DW_OP_LLVM_fragment, 64, 64), !8)
  call rogcc void @checkpoint(), !dbg !9
  %sum = add i64 %a, %b, !dbg !9
  ret i64 %sum, !dbg !9
}

!llvm.dbg.cu = !{!0}
!llvm.module.flags = !{!2}
!0 = distinct !DICompileUnit(language: DW_LANG_Go, file: !1, producer: "ROG", isOptimized: true, runtimeVersion: 0, emissionKind: FullDebug)
!1 = !DIFile(filename: "main.go", directory: "/")
!2 = !{i32 2, !"Debug Info Version", i32 3}
!3 = !DISubroutineType(types: !{})
!4 = distinct !DISubprogram(name: "inspect", scope: !1, file: !1, line: 1, type: !3, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !0, retainedNodes: !5)
!5 = !{!7}
!6 = !DICompositeType(tag: DW_TAG_structure_type, name: "Pair", size: 128)
!7 = !DILocalVariable(name: "local", arg: 1, scope: !4, file: !1, line: 1, type: !6)
!8 = !DILocation(line: 0, scope: !4)
!9 = !DILocation(line: 2, scope: !4)
