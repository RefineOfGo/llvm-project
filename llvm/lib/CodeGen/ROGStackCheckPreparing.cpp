#include "llvm/ADT/STLExtras.h"
#include "llvm/CodeGen/Passes.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Module.h"
#include "llvm/InitializePasses.h"
#include "llvm/Pass.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Target/ROGRuntimeSymbols.h"
#include "llvm/TargetParser/Triple.h"
#include "llvm/Transforms/Utils/BasicBlockUtils.h"
#include "ROGFunctionUtils.h"

using namespace llvm;

namespace {
struct ROGStackCheckPreparing : public ModulePass {
    static char ID;
    ROGStackCheckPreparing();

public:
    bool runOnModule(Module &mod) override;
};
}

char ROGStackCheckPreparing::ID = 0;

INITIALIZE_PASS(
    ROGStackCheckPreparing,
    "rog-stack-check-preparing",
    "Preparations and verifications for ROG Stack Check",
    false,  // cfg
    false   // analysis
)

ModulePass *llvm::createROGStackCheckPreparingPass() {
    return new ROGStackCheckPreparing();
}

ROGStackCheckPreparing::ROGStackCheckPreparing() : ModulePass(ID) {
    initializeROGStackCheckPreparingPass(*PassRegistry::getPassRegistry());
}

bool ROGStackCheckPreparing::runOnModule(Module &mod) {
    if (!mod.getTargetTriple().isAArch64ROGLinuxGNU())
        return false;

    if (llvm::none_of(mod, [](const Function &F) {
            return F.hasFnAttribute(kROGStackCheckAttr);
        }))
        return false;

    // Plugins share the runtime's TLS slot.
    Type *i64 = Type::getInt64Ty(mod.getContext());
    auto *var = mod.getNamedGlobal(kROGStackLimit);
    if (!var) {
        if (mod.getNamedValue(kROGStackLimit))
            report_fatal_error("rog_stack_limit must be a global variable");
        new GlobalVariable(mod, i64, false, GlobalValue::ExternalLinkage,
                           nullptr, kROGStackLimit, nullptr,
                           GlobalValue::InitialExecTLSModel);
        return true;
    }

    if (!var->isDeclaration() || !var->hasExternalLinkage())
        report_fatal_error("rog_stack_limit must be a strong external declaration");
    if (var->getValueType() != i64)
        report_fatal_error("rog_stack_limit must have type i64");
    const auto Model = var->getThreadLocalMode();
    if (Model != GlobalValue::InitialExecTLSModel &&
        Model != GlobalValue::LocalExecTLSModel)
        report_fatal_error("rog_stack_limit requires initialexec or localexec TLS");
    return false;
}
