#include "ir/IRUtils.h"

namespace IRpass {
//删除指令
void removeInstruction(sysy::Instruction* inst) {
    if (!inst) return;
    if (auto block = inst->getParent()) {
        auto& instList = block->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ++it) {
            if (it->get() == inst) {
                instList.erase(it);
                return;
            }
        }
    }
}
} // namespace irutil
