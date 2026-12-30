; RUN: llc -mtriple=aarch64-rog-linux-gnu -verify-machineinstrs < %s -o /dev/null

declare void @callee()
define void @nosplit() uwtable {
  call void @callee()
  ret void
}

; No stack check is emitted for a frameless leaf.
define void @leaf() "rog-stack-check" {
  ret void
}
