//===- ROGTLSReserve.cpp --------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "ROGTLSReserve.h"
#include "Config.h"
#include "InputSection.h"
#include "LinkerScript.h"
#include "OutputSections.h"
#include "SyntheticSections.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/BinaryFormat/ELF.h"

using namespace llvm;
using namespace llvm::ELF;
using namespace lld;
using namespace lld::elf;

namespace {
constexpr size_t rogTLSReserveSize = 16;

struct ROGTLSLayout {
  uint16_t machine;
  StringLiteral name;
  int64_t tpOffset;

  // Variant I starts after the TCB. Variant II ends at TP.
  bool atStart() const { return tpOffset >= 0; }
};

const ROGTLSLayout *getLayout(const Ctx &ctx) {
  static constexpr ROGTLSLayout layouts[] = {
      {EM_X86_64, "AMD64", -16},
      {EM_AARCH64, "AArch64", 16},
      {EM_RISCV, "RISC-V", 0},
  };
  for (const auto &layout : layouts)
    if (layout.machine == ctx.arg.emachine)
      return &layout;
  return nullptr;
}

class ROGTLSReserveSection final : public SyntheticSection {
public:
  ROGTLSReserveSection(Ctx &ctx, const ROGTLSLayout &layout)
      : SyntheticSection(ctx,
                         layout.atStart() ? ".rog_tls_reserve"
                                          : ".tbss.rog_tls_reserve",
                         layout.atStart() ? SHT_PROGBITS : SHT_NOBITS,
                         SHF_ALLOC | SHF_WRITE | SHF_TLS, 8) {
    bss = !layout.atStart();
  }

  size_t getSize() const override { return rogTLSReserveSize; }
  void writeTo(uint8_t *buf) override {
    if (!bss)
      memset(buf, 0, getSize());
  }
};
} // namespace

void elf::maybeAddROGTLSReserve(Ctx &ctx) {
  if (ctx.arg.shared || ctx.arg.relocatable || ctx.arg.oFormatBinary ||
      ctx.arg.ekind != ELF64LEKind ||
      (ctx.arg.osabi != ELFOSABI_NONE && ctx.arg.osabi != ELFOSABI_GNU))
    return;
  const auto *layout = getLayout(ctx);
  if (!layout)
    return;

  // LLD preserves input order among equally ranked TLS output sections.
  ctx.in.rogTLSReserve = std::make_unique<ROGTLSReserveSection>(ctx, *layout);
  auto &sections = ctx.inputSections;
  sections.insert(layout->atStart() ? sections.begin() : sections.end(),
                  ctx.in.rogTLSReserve.get());
}

void elf::placeROGTLSReserveAtEnd(Ctx &ctx) {
  InputSection *reserve = ctx.in.rogTLSReserve.get();
  if (!reserve || getLayout(ctx)->atStart())
    return;

  auto *out = dyn_cast_or_null<OutputSection>(reserve->parent);
  if (!out)
    return;

  InputSectionDescription *lastISD = nullptr;
  bool found = false;
  for (SectionCommand *cmd : out->commands) {
    auto *isd = dyn_cast<InputSectionDescription>(cmd);
    if (!isd)
      continue;
    lastISD = isd;
    llvm::erase_if(isd->sections, [&](InputSection *isec) {
      if (isec != reserve)
        return false;
      found = true;
      return true;
    });
  }
  if (found && lastISD)
    lastISD->sections.push_back(reserve);
}

void elf::alignROGTLSReserve(Ctx &ctx) {
  if (!ctx.in.rogTLSReserve || !ctx.tlsPhdr)
    return;
  const auto &layout = *getLayout(ctx);
  if (!layout.atStart())
    return;

  // Keep the first TLS byte at the requested TP offset. The loader may
  // reuse any preceding alignment gap for another module.
  auto *first = ctx.tlsPhdr->firstSec;
  first->addrExpr = [&ctx, base = first->addrExpr, offset = layout.tpOffset] {
    uint64_t addr = base ? base().getValue() : ctx.script->getDot();
    return alignToPowerOf2(addr - offset, ctx.tlsPhdr->p_align) + offset;
  };
}

void elf::verifyROGTLSReserve(Ctx &ctx) {
  auto *reserve = ctx.in.rogTLSReserve.get();
  if (!reserve)
    return;

  const auto &layout = *getLayout(ctx);
  auto *tls = ctx.tlsPhdr;
  if (tls && reserve->parent) {
    uint64_t addr = reserve->getVA();
    bool atEdge = layout.atStart()
                      ? addr == tls->p_vaddr
                      : addr + reserve->getSize() == tls->p_vaddr + tls->p_memsz;
    if (atEdge && ((addr - layout.tpOffset) & (tls->p_align - 1)) == 0)
      return;
  }
  Err(ctx) << layout.name << " ROG TLS reserve must start at TP"
           << (layout.tpOffset >= 0 ? "+" : "") << layout.tpOffset;
}
