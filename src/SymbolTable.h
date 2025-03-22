#pragma once

#include "IR.h"
#include <cassert>
#include <memory>

namespace sysy {

class SymbolTable {
  enum ScopeKind{
    Module,
    Function,
    Block,
  };
private:
  BasicBlock *block;
  BasicBlock::iterator position;

public:
  IRBuilder() = default;
  IRBuilder(BasicBlock *block) : block(block), position(block->end()) {}
  IRBuilder(BasicBlock *block, BasicBlock::iterator position)
      : block(block), position(position) {}

    };

} // namespace sysy