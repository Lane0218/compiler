#ifndef IR_PASSES_CONSTANT_FOLDING_H
#define IR_PASSES_CONSTANT_FOLDING_H

#include "ir/IR.h"
#include "ir/IRPass.h"
#include <map>
#include <vector>
#include <memory>
#include <unordered_map>
#include <unordered_set>

namespace sysy {
    class Function;
    class Instruction;
    class BinaryInst;
    class UnaryInst;
    class PhiInst;
    class StoreInst;
    class LoadInst;
    class Value;
    class BasicBlock;
}

namespace IRpass {

// 前向声明
class SCCPAnalysis;

// SCCP Pass 类声明
class SCCP : public FunctionPass {
private:
    std::unique_ptr<SCCPAnalysis> sccpAnalysis;
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;
    
public:
    SCCP();
    bool runOnFunction(sysy::Function* function) override;
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);
};

} // namespace IRpass

#endif // IR_PASSES_CONSTANT_FOLDING_H