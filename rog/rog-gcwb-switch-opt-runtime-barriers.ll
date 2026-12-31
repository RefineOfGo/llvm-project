; RUN: opt -passes=rog-gcwb-switch-opt -S %s | FileCheck %s --check-prefix=OPT
; RUN: opt -passes=rog-gcwb-switch-opt -rog-gcwb-switch-opt-budget=3 -S %s | FileCheck %s --check-prefix=AGE

@ROG_GCWB_SWITCH = external global { { { { i8 } } }, [127 x i8] }

declare void @ptrmap_dst_bulk_write_barrier(ptr, i64, i64, ptr, i64)
declare void @rog_write_barrier_2(i64, i64)
declare void @rog_ptrmap_dst_bulk_write_barrier(ptr, ptr, i64)
; <rog_runtime::gc::wb_buffer::WbBuffer>::typed_bulk_pre_write::<rog_runtime::ffi::gotype::GoPtr>
declare void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_(ptr, ptr)
; Same symbol with a ThinLTO promotion suffix.
declare void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_.llvm.123456(ptr, ptr)
; <rog_runtime::gc::wb_buffer::WbBuffer>::typed_bulk_pre_write_fair::<u8>
declare void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer25typed_bulk_pre_write_fairhEBa_(ptr, ptr)
; <rog_runtime::gc::wb_buffer::WbBuffer>::typed_dst_bulk_write_barrier::<u8>
declare void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_dst_bulk_write_barrierhEBa_(ptr)
; <rog_runtime::gc::wb_buffer::WbBuffer>::typed_src_bulk_write_barrier::<u8>
declare void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_src_bulk_write_barrierhEBa_(ptr)
; <rog_runtime::gc::wb_buffer::WbBuffer>::bulk_pre_write_fair
declare void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer19bulk_pre_write_fair(ptr, ptr, i64)
; Negative: <rog_runtime::gc::wb_buffer::WbBuffer>::flush_via_guard (must stay blocking)
declare void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer15flush_via_guard(ptr)
; Negative: <rog_runtime::gc::wb_buffer::WbBuffer>::typed_bulk_pre_write::<u8>::{closure#0} (must stay blocking)
declare void @_RNCINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writehE0EBa_()

declare void @llvm.lifetime.start.p0(i64 immarg, ptr nocapture)
declare void @llvm.lifetime.end.p0(i64 immarg, ptr nocapture)
declare i1 @llvm.expect.i1(i1, i1)
declare void @llvm.assume(i1)
declare void @llvm.experimental.noalias.scope.decl(metadata)
declare token @llvm.experimental.gc.statepoint.p0(i64 immarg, i32 immarg, ptr, i32 immarg, i32 immarg, ...)

define i8 @typed_bulk_pre_write_chain_with_lifetimes(ptr %dst0, ptr %dst1) gc "rog" {
; OPT-LABEL: define i8 @typed_bulk_pre_write_chain_with_lifetimes(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_.llvm.123456(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: ret i8 %l0
entry:
  %tmp0 = alloca ptr, align 8
  %tmp1 = alloca ptr, align 8
  call void @llvm.lifetime.start.p0(i64 8, ptr %tmp0)
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %c0 = icmp ne i8 %l0, 0
  %e0 = call i1 @llvm.expect.i1(i1 %c0, i1 false)
  br i1 %e0, label %wb0, label %cont0

wb0:
  call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_(ptr %dst0, ptr %tmp0)
  br label %cont0

cont0:
  call void @llvm.lifetime.end.p0(i64 8, ptr %tmp0)
  call void @llvm.lifetime.start.p0(i64 8, ptr %tmp1)
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %c1 = icmp ne i8 %l1, 0
  %e1 = call i1 @llvm.expect.i1(i1 %c1, i1 false)
  br i1 %e1, label %wb1, label %cont1

wb1:
  call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_.llvm.123456(ptr %dst1, ptr %tmp1)
  br label %cont1

cont1:
  call void @llvm.lifetime.end.p0(i64 8, ptr %tmp1)
  ret i8 %l1
}

define i8 @other_runtime_wb_entries(ptr %a, ptr %b) gc "rog" {
; OPT-LABEL: define i8 @other_runtime_wb_entries(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: call void @ptrmap_dst_bulk_write_barrier(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer25typed_bulk_pre_write_fairhEBa_(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_dst_bulk_write_barrierhEBa_(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_src_bulk_write_barrierhEBa_(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer19bulk_pre_write_fair(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @rog_write_barrier_2(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: call void @rog_ptrmap_dst_bulk_write_barrier(
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: ret i8 %l0
entry:
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @ptrmap_dst_bulk_write_barrier(ptr %a, i64 8, i64 1, ptr %b, i64 1)
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer25typed_bulk_pre_write_fairhEBa_(ptr %a, ptr %b)
  %l2 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_dst_bulk_write_barrierhEBa_(ptr %a)
  %l3 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer28typed_src_bulk_write_barrierhEBa_(ptr %b)
  %l4 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer19bulk_pre_write_fair(ptr %a, ptr %b, i64 1)
  %l5 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @rog_write_barrier_2(i64 0, i64 0)
  %l6 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @rog_ptrmap_dst_bulk_write_barrier(ptr %a, ptr %b, i64 1)
  %l7 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  ret i8 %l7
}

define i8 @statepoint_typed_bulk_pre_write(ptr %a, ptr %b) gc "rog" {
; OPT-LABEL: define i8 @statepoint_typed_bulk_pre_write(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: call token {{.*}}@llvm.experimental.gc.statepoint.p0({{.*}}@_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: ret i8 %l0
entry:
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %sp = call token (i64, i32, ptr, i32, i32, ...) @llvm.experimental.gc.statepoint.p0(i64 0, i32 0, ptr elementtype(void (ptr, ptr)) @_RINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writeNtNtNtBa_3ffi6gotype5GoPtrEBa_, i32 2, i32 0, ptr %a, ptr %b, i32 0, i32 0)
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  ret i8 %l1
}

define i8 @unwhitelisted_wb_buffer_method_still_blocks(ptr %buf) gc "rog" {
; OPT-LABEL: define i8 @unwhitelisted_wb_buffer_method_still_blocks(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: call void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer15flush_via_guard(
; OPT: %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: ret i8 %l1
entry:
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RNvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB5_8WbBuffer15flush_via_guard(ptr %buf)
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  ret i8 %l1
}

define i8 @nested_closure_in_typed_wb_still_blocks() gc "rog" {
; OPT-LABEL: define i8 @nested_closure_in_typed_wb_still_blocks(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: call void @_RNCINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writehE0EBa_(
; OPT: %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT: ret i8 %l1
entry:
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @_RNCINvMsa_NtNtCsSWFzSGxQpo_11rog_runtime2gc9wb_bufferNtB6_8WbBuffer20typed_bulk_pre_writehE0EBa_()
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  ret i8 %l1
}

define i8 @marker_intrinsics_do_not_age_load(i1 %cond) gc "rog" {
; OPT-LABEL: define i8 @marker_intrinsics_do_not_age_load(
; OPT: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; OPT-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; OPT: ret i8 %l0
; AGE-LABEL: define i8 @marker_intrinsics_do_not_age_load(
; AGE: %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; AGE-NOT: load atomic i8, ptr @ROG_GCWB_SWITCH
; AGE: ret i8 %l0
entry:
  %slot = alloca i64, align 8
  %l0 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  call void @llvm.lifetime.start.p0(i64 8, ptr %slot)
  %e = call i1 @llvm.expect.i1(i1 %cond, i1 false)
  call void @llvm.assume(i1 %e)
  call void @llvm.experimental.noalias.scope.decl(metadata !0)
  call void @llvm.lifetime.end.p0(i64 8, ptr %slot)
  %l1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  ret i8 %l1
}

!0 = !{!1}
!1 = distinct !{!1, !2}
!2 = distinct !{!2}
