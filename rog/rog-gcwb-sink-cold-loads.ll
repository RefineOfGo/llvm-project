; RUN: opt -passes=rog-gcwb-switch-opt -S %s | FileCheck %s

@ROG_GCWB_SWITCH = external global { { { { i8 } } }, [127 x i8] }

declare rogcc void @pre_write_2(i64, i64)
declare void @clobber()

; Single write barrier: old load + freeze sink across seq_cst ROG_GCWB_SWITCH
; into the cold barrier block.
define void @sink_single_wb(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_single_wb(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK-NOT:   freeze
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  %old.fr = freeze i64 %old
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old.fr, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  %old.fr = freeze i64 %old
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old.fr, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Rust AtomicBool::load lowers to `trunc i8 to i1`.
define void @sink_trunc_bool(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_trunc_bool(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK:       %cond = trunc i8 %sw to i1
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  %old.fr = freeze i64 %old
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old.fr, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  %old.fr = freeze i64 %old
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = trunc i8 %sw to i1
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old.fr, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Inverted condition: `icmp eq i8 %sw, 0` puts the cold block on the false edge.
define void @sink_inverted_eq(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_inverted_eq(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       br i1 %cond, label %wb.done, label %wb.slow
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp eq i8 %sw, 0
  br i1 %cond, label %wb.done, label %wb.slow

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Non-aliasing intervening store does not block sinking.
define void @sink_across_noalias_store(ptr noalias %slot, ptr noalias %other, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_across_noalias_store(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       store i64 42, ptr %other, align 8
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  store i64 42, ptr %other, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Potentially aliasing store must block sinking.
define void @no_sink_across_aliasing_store(ptr %slot, ptr %other, i64 %new) gc "rog" {
; CHECK-LABEL: define void @no_sink_across_aliasing_store(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  store i64 42, ptr %other, align 8
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
entry:
  %old = load i64, ptr %slot, align 8
  store i64 42, ptr %other, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Intervening call must block sinking.
define void @no_sink_across_call(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @no_sink_across_call(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call void @clobber()
entry:
  %old = load i64, ptr %slot, align 8
  call void @clobber()
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Load also used on fast path must not be sunk.
define i64 @no_sink_multi_use(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define i64 @no_sink_multi_use(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret i64 %old
}

; Two sequential write barriers: ROG_GCWB_SWITCH load is deduplicated and both
; old-value loads sink into their respective cold blocks.
define void @sink_two_sequential_wbs(ptr %s1, ptr %s2, i64 %n1, i64 %n2) gc "rog" {
; CHECK-LABEL: define void @sink_two_sequential_wbs(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %s1
; CHECK:       %sw1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK-LABEL: wb1.slow:
; CHECK-NEXT:  %o1 = load i64, ptr %s1, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %o1, i64 %n1)
; CHECK-LABEL: mid:
; CHECK:       store i64 %n1, ptr %s1, align 8
; CHECK-NOT:   load i64, ptr %s2
; CHECK-NOT:   load atomic i8, ptr @ROG_GCWB_SWITCH
; CHECK:       %c2 = icmp ne i8 %sw1, 0
; CHECK:       br i1 %c2, label %wb2.slow, label %done
; CHECK-LABEL: wb2.slow:
; CHECK-NEXT:  %o2 = load i64, ptr %s2, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %o2, i64 %n2)
entry:
  %o1 = load i64, ptr %s1, align 8
  %sw1 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %c1 = icmp ne i8 %sw1, 0
  br i1 %c1, label %wb1.slow, label %mid

wb1.slow:
  call rogcc void @pre_write_2(i64 %o1, i64 %n1)
  br label %mid

mid:
  store i64 %n1, ptr %s1, align 8
  %o2 = load i64, ptr %s2, align 8
  %sw2 = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %c2 = icmp ne i8 %sw2, 0
  br i1 %c2, label %wb2.slow, label %done

wb2.slow:
  call rogcc void @pre_write_2(i64 %o2, i64 %n2)
  br label %done

done:
  store i64 %n2, ptr %s2, align 8
  ret void
}

; Release atomic store blocks sinking a load from an escaped/captured pointer
; even when pointers are noalias.
define void @no_sink_across_release_store(ptr noalias %slot, ptr noalias %other, i64 %new) gc "rog" {
; CHECK-LABEL: define void @no_sink_across_release_store(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  store atomic i64 42, ptr %other release, align 8
entry:
  %old = load i64, ptr %slot, align 8
  store atomic i64 42, ptr %other release, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Volatile store acts as a barrier even when pointers are noalias.
define void @no_sink_across_volatile_store(ptr noalias %slot, ptr noalias %other, i64 %new) gc "rog" {
; CHECK-LABEL: define void @no_sink_across_volatile_store(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  store volatile i64 42, ptr %other, align 8
entry:
  %old = load i64, ptr %slot, align 8
  store volatile i64 42, ptr %other, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Masked switch condition: `(sw & 1) != 0`.
define void @sink_and_one_cond(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_and_one_cond(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK:       %mask = and i8 %sw, 1
; CHECK:       %cond = icmp ne i8 %mask, 0
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %mask = and i8 %sw, 1
  %cond = icmp ne i8 %mask, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Full single-use gep -> load -> freeze -> ptrtoint chain sinks together in
; def-before-use order.
define void @sink_gep_load_freeze_ptrtoint(ptr %base, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_gep_load_freeze_ptrtoint(
; CHECK-LABEL: entry:
; CHECK-NOT:   getelementptr
; CHECK-NOT:   load ptr, ptr
; CHECK-NOT:   freeze
; CHECK-NOT:   ptrtoint
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %slot = getelementptr i8, ptr %base, i64 16
; CHECK-NEXT:  %old = load ptr, ptr %slot, align 8
; CHECK-NEXT:  %old.fr = freeze ptr %old
; CHECK-NEXT:  %old.int = ptrtoint ptr %old.fr to i64
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old.int, i64 %new)
entry:
  %slot = getelementptr i8, ptr %base, i64 16
  %old = load ptr, ptr %slot, align 8
  %old.fr = freeze ptr %old
  %old.int = ptrtoint ptr %old.fr to i64
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old.int, i64 %new)
  br label %wb.done

wb.done:
  ret void
}

; Shared gep used by the hot-path store stays in entry while load/freeze/cast
; sink into wb.slow.
define void @sink_keep_shared_gep(ptr %base, i64 %new) gc "rog" {
; CHECK-LABEL: define void @sink_keep_shared_gep(
; CHECK-LABEL: entry:
; CHECK:       %slot = getelementptr i8, ptr %base, i64 16
; CHECK-NOT:   load ptr, ptr %slot
; CHECK-NOT:   freeze
; CHECK-NOT:   ptrtoint
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK:       br i1 %cond, label %wb.slow, label %wb.done
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load ptr, ptr %slot, align 8
; CHECK-NEXT:  %old.fr = freeze ptr %old
; CHECK-NEXT:  %old.int = ptrtoint ptr %old.fr to i64
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old.int, i64 %new)
entry:
  %slot = getelementptr i8, ptr %base, i64 16
  %old = load ptr, ptr %slot, align 8
  %old.fr = freeze ptr %old
  %old.int = ptrtoint ptr %old.fr to i64
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old.int, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Load referenced by a PHINode in ColdBB must not be sunk (would violate SSA
; dominance of PHI operand).
define void @no_sink_used_by_cold_phi(ptr %slot, i64 %new) gc "rog" {
; CHECK-LABEL: define void @no_sink_used_by_cold_phi(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  %p = phi i64 [ %old, %entry ]
  call rogcc void @pre_write_2(i64 %p, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Under null_pointer_is_valid, sinking is allowed when there are no intervening
; writes and HotBB immediately accesses the same pointer.
define void @sink_null_ptr_valid_hot_store(ptr %slot, i64 %new) null_pointer_is_valid gc "rog" {
; CHECK-LABEL: define void @sink_null_ptr_valid_hot_store(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Under null_pointer_is_valid, do not sink an unverified pointer across an
; intervening store (would expose the store before a nil-deref panic).
define void @no_sink_null_ptr_valid_across_store(ptr noalias %slot, ptr noalias %other, i64 %new) null_pointer_is_valid gc "rog" {
; CHECK-LABEL: define void @no_sink_null_ptr_valid_across_store(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  store i64 42, ptr %other, align 8
entry:
  %old = load i64, ptr %slot, align 8
  store i64 42, ptr %other, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Under null_pointer_is_valid, a proven dereferenceable pointer cannot trap and
; may still sink across a non-aliasing store.
define void @sink_null_ptr_valid_deref_across_store(ptr noalias dereferenceable(8) %slot, ptr noalias %other, i64 %new) null_pointer_is_valid gc "rog" {
; CHECK-LABEL: define void @sink_null_ptr_valid_deref_across_store(
; CHECK-LABEL: entry:
; CHECK-NOT:   load i64, ptr %slot
; CHECK:       store i64 42, ptr %other, align 8
; CHECK-LABEL: wb.slow:
; CHECK-NEXT:  %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  call rogcc void @pre_write_2(i64 %old, i64 %new)
entry:
  %old = load i64, ptr %slot, align 8
  store i64 42, ptr %other, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  store i64 %new, ptr %slot, align 8
  ret void
}

; Under null_pointer_is_valid, do not sink an unverified pointer when HotBB
; does not access it (would make nil-deref panic depend on GC marking state).
define void @no_sink_null_ptr_valid_no_hot_access(ptr %slot, i64 %new) null_pointer_is_valid gc "rog" {
; CHECK-LABEL: define void @no_sink_null_ptr_valid_no_hot_access(
; CHECK-LABEL: entry:
; CHECK:       %old = load i64, ptr %slot, align 8
; CHECK-NEXT:  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
entry:
  %old = load i64, ptr %slot, align 8
  %sw = load atomic i8, ptr @ROG_GCWB_SWITCH seq_cst, align 1
  %cond = icmp ne i8 %sw, 0
  br i1 %cond, label %wb.slow, label %wb.done

wb.slow:
  call rogcc void @pre_write_2(i64 %old, i64 %new)
  br label %wb.done

wb.done:
  ret void
}
