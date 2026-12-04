#ifndef LLVM_LIB_CODEGEN_ROGRUNTIMESYMBOLS_H
#define LLVM_LIB_CODEGEN_ROGRUNTIMESYMBOLS_H

namespace llvm {
static const char *        kROGStackLimit           = "rog_stack_limit";
static const char *        kROGStackCheckFn         = "rog_morestack_abi";
static const char *        kROGStackCheckFnLarge    = "rog_morestack_abi_large";
static const char *        kROGStackCheckAttr       = "rog-stack-check";
static const unsigned long kROGStackRedZoneSize     = 1024;
// Stackmap ID at the return PC of the pre-prologue stack-growth call.
// The compact blob records the entry frame separately from the body layout.
static const unsigned long long kROGPrologueEntryStackMapID = 1ULL << 62;
}

#endif
