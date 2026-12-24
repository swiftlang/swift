; RUN: %swift-llvm-opt -passes=swift-llvm-arc-optimize %s | %FileCheck %s

; Check that release motion doesn't move a release or eliminate a
; retain/release pair across another release.

declare ptr @swift_retain(ptr returned) nounwind
declare void @swift_release(ptr captures(none)) nounwind
declare void @swift_unknownObjectRelease(ptr captures(none)) nounwind
declare void @swift_bridgeObjectRelease(ptr captures(none)) nounwind

declare void @user(ptr) nounwind

; CHECK-LABEL: @keep_order_of_releases(
; CHECK-NEXT: entry:
; CHECK-NEXT: call void @user(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %B)
; CHECK-NEXT: ret void
define void @keep_order_of_releases(ptr %A, ptr %B) {
entry:
  call void @user(ptr %A)
  call void @swift_release(ptr %A)
  call void @swift_release(ptr %B)
  ret void
}

; CHECK-LABEL: @keep_order_of_all_kinds_of_releases(
; CHECK-NEXT: entry:
; CHECK-NEXT: call void @user(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %A)
; CHECK-NEXT: call void @swift_unknownObjectRelease(ptr %B)
; CHECK-NEXT: call void @swift_bridgeObjectRelease(ptr %C)
; CHECK-NEXT: call void @llvm.objc.release(ptr %D)
; CHECK-NEXT: call void @swift_release(ptr %E)
; CHECK-NEXT: ret void
define void @keep_order_of_all_kinds_of_releases(ptr %A, ptr %B, ptr %C, ptr %D, ptr %E) {
entry:
  call void @user(ptr %A)
  call void @swift_release(ptr %A)
  call void @swift_unknownObjectRelease(ptr %B)
  call void @swift_bridgeObjectRelease(ptr %C)
  call void @llvm.objc.release(ptr %D)
  call void @swift_release(ptr %E)
  ret void
}

; CHECK-LABEL: @move_release_up_to_preceding_release(
; CHECK-NEXT: entry:
; CHECK-NEXT: call void @user(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %B)
; CHECK-NEXT: %x = add i64 %X, 1
; CHECK-NEXT: ret i64 %x
define i64 @move_release_up_to_preceding_release(ptr %A, ptr %B, i64 %X) {
entry:
  call void @user(ptr %A)
  call void @swift_release(ptr %A)
  %x = add i64 %X, 1
  call void @swift_release(ptr %B)
  ret i64 %x
}

; CHECK-LABEL: @dont_remove_pair_around_release(
; CHECK-NEXT: entry:
; CHECK-NEXT: call ptr @swift_retain(ptr %A)
; CHECK-NEXT: call void @swift_release(ptr %B)
; CHECK-NEXT: call void @swift_release(ptr %A)
; CHECK-NEXT: ret void
define void @dont_remove_pair_around_release(ptr %A, ptr %B) {
entry:
  call ptr @swift_retain(ptr %A)
  call void @swift_release(ptr %B)
  call void @swift_release(ptr %A)
  ret void
}

; CHECK-LABEL: @dont_remove_nested_pairs_around_release(
; CHECK-NEXT: entry:
; CHECK-NEXT: call ptr @swift_retain(ptr %A)
; CHECK-NEXT: call ptr @swift_retain(ptr %C)
; CHECK-NEXT: call void @swift_release(ptr %B)
; CHECK-NEXT: call void @swift_release(ptr %C)
; CHECK-NEXT: call void @swift_release(ptr %A)
; CHECK-NEXT: ret void
define void @dont_remove_nested_pairs_around_release(ptr %A, ptr %B, ptr %C) {
entry:
  call ptr @swift_retain(ptr %A)
  call ptr @swift_retain(ptr %C)
  call void @swift_release(ptr %B)
  call void @swift_release(ptr %C)
  call void @swift_release(ptr %A)
  ret void
}
