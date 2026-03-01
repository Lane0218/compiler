/**
 * @file ARMPreRegAllocInstructionCombining.cpp
 * @brief ARM寄存器分配前指令合并优化Pass实现
 *
 * 本文件实现了ARM寄存器分配前指令合并优化Pass，专门处理不需要准确寄存器
 * 生命周期信息的优化。该Pass在寄存器分配前执行，操作虚拟寄存器。
 */

#include "passes/preOpt/ARMPreRegAllocInstructionCombining.h"
#include "ARMInstruction.h"
#include "Debug.h"
#include <vector>
#include <algorithm>

namespace Target {
namespace ARM {

bool ARMPreRegAllocInstructionCombining::runOnFunction(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMPreRegAllocInstructionCombining: 无效的函数");
        return false;
    }

    bool changed = false;

    // 对每个基本块尝试合并指令
    for (auto& bb : func->getBasicBlocks()) {
        if (!bb) {
            continue;
        }

        // 添加调试信息
        size_t originalInstCount = bb->getInstructions().size();

        if (combineInstructions(bb.get())) {
            changed = true;

            // 输出优化结果
            size_t newInstCount = bb->getInstructions().size();
            Utils::Debug::debug("ARMPreRegAllocInstructionCombining: 基本块 " + bb->getName() +
                              " 指令数从 " + std::to_string(originalInstCount) +
                              " 减少到 " + std::to_string(newInstCount));
        }
    }

    if (changed) {
        Utils::Debug::debug("ARMPreRegAllocInstructionCombining: 函数 " + func->getName() + " 已优化");
    }

    return changed;
}

bool ARMPreRegAllocInstructionCombining::combineInstructions(ARMBasicBlock* bb) {
    if (!bb) {
        return false;
    }

    bool changed = false;

    // 添加调试信息
    Utils::Debug::debug("ARMPreRegAllocInstructionCombining: 处理基本块 " + bb->getName() +
                      "，包含 " + std::to_string(bb->getInstructions().size()) + " 条指令");

    // 寄存器分配前只进行与寄存器分配无关的优化

    // ARM特有的优化 - 这些可以在寄存器分配前安全进行
    if (combineConditionalInstructions(bb)) {
        changed = true;
    }

    if (generateCompoundInstructions(bb)) {
        changed = true;
    }

    // 寻址模式优化移动到PostRegAlloc阶段，因为：
    // 1. 寄存器分配会影响寻址模式
    // 2. 大部分寻址模式在分配后产生
    // 3. 需要看到最终的物理寄存器使用情况

    // 以下优化需要准确的寄存器生命周期信息，应该移到寄存器分配后进行：
    // - removeRedundantSelfMoves (自我赋值MOV删除)
    // - optimizeNonAdjacentMoves (非连续MOV优化)
    // - optimizeRegisterTransferAroundStackOps (栈操作周围的寄存器传输优化)
    // - 相邻MOV指令合并

    // 相邻指令合并也应该在寄存器分配后进行，因为涉及寄存器生命周期
    // 这里暂时禁用，将在PostRegAlloc阶段实现

    return changed;
}











// ARM特有的优化方法（暂时提供占位符实现）

bool ARMPreRegAllocInstructionCombining::combineConditionalInstructions(ARMBasicBlock* bb) {
    // TODO: 实现ARM条件执行指令合并
    // 利用ARM的条件执行特性合并简单的分支
    (void)bb; // 避免未使用参数警告
    return false;
}

bool ARMPreRegAllocInstructionCombining::generateCompoundInstructions(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().size() < 2) {
        return false;
    }
    return false;
    bool changed = false;

    // 重新启用MADD生成，包含新的MUL+LOAD+ADD模式优化
    // TODO: 继续完善MADD优化的语义正确性

    // 查找MUL + ADD模式生成MADD指令
    for (size_t i = 0; i + 1 < bb->getInstructions().size(); i++) {
        auto& inst1 = bb->getInstructions()[i];
        auto& inst2 = bb->getInstructions()[i + 1];

        if (!inst1 || !inst2) {
            continue;
        }

        auto* mulInst = static_cast<ARMInstruction*>(inst1.get());
        auto* addInst = static_cast<ARMInstruction*>(inst2.get());

        // 检查是否为MUL + ADD模式
        if (mulInst->getType() == ARMInstrType::MUL &&
            addInst->getType() == ARMInstrType::ADD &&
            mulInst->getNumOperands() >= 3 &&
            addInst->getNumOperands() >= 3) {

            // 取消过于保守的策略，允许在基本块内部进行MADD优化
            // 但保留寄存器大小一致性检查

            const auto mulDst = mulInst->getOperand(0);   // rx
            const auto mulSrc1 = mulInst->getOperand(1);  // r1
            const auto mulSrc2 = mulInst->getOperand(2);  // r2

            const auto addDst = addInst->getOperand(0);   // r0
            const auto addSrc1 = addInst->getOperand(1);  // 第一个加数
            const auto addSrc2 = addInst->getOperand(2);  // 第二个加数

            // 确保所有操作数都是寄存器（不包含常量）
            if (!mulDst.isRegister() || !mulSrc1.isRegister() || !mulSrc2.isRegister() ||
                !addDst.isRegister() || !addSrc1.isRegister() || !addSrc2.isRegister()) {
                continue;
            }

            // 检查是否有立即数操作数，如果有则跳过
            if (mulSrc1.isImmediate() || mulSrc2.isImmediate() ||
                addSrc1.isImmediate() || addSrc2.isImmediate()) {
                continue;
            }

            // 简化策略：只处理纯32位整数寄存器的情况，避免复杂的扩展操作
            // 检查所有寄存器都是32位整数寄存器
            if (mulDst.getRegType() != ARMRegType::INTEGER ||
                mulSrc1.getRegType() != ARMRegType::INTEGER ||
                mulSrc2.getRegType() != ARMRegType::INTEGER ||
                addDst.getRegType() != ARMRegType::INTEGER ||
                addSrc1.getRegType() != ARMRegType::INTEGER ||
                addSrc2.getRegType() != ARMRegType::INTEGER) {
                continue;
            }

            // 检查ADD指令是否使用了扩展操作符（如UXTW），如果有则跳过
            // 因为MADD指令不支持扩展操作符，需要保持原有的扩展语义
            if (addInst->getNumOperands() > 3) {
                // 如果ADD指令有超过3个操作数，可能包含扩展操作符
                continue;
            }

            // 额外的安全检查：确保MUL的源操作数不会与ADD的目标操作数产生冲突
            // 这可以避免在MADD指令中同一个寄存器既作为源又作为目标时的潜在问题
            if (mulSrc1.getValue() == addDst.getValue() || mulSrc2.getValue() == addDst.getValue()) {
                // 如果MUL的源操作数与ADD的目标操作数相同，跳过优化
                // 因为这可能导致寄存器依赖问题
                continue;
            }

            // 模式1: MUL rx, r1, r2; ADD r0, rx, r3 -> MADD r0, r1, r2, r3
            if (addSrc1.getValue() == mulDst.getValue()) {
                // 检查MUL的目标寄存器在ADD之后是否还被使用
                if (!isRegisterUsedAfter(bb, i + 2, mulDst.getValue())) {

                    Utils::Debug::debug(std::string("发现MADD模式1: ") +
                                      "MUL r" + std::to_string(static_cast<int>(mulDst.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(mulSrc1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(mulSrc2.getValue())) +
                                      "; ADD r" + std::to_string(static_cast<int>(addDst.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(addSrc1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(addSrc2.getValue())));
                    // 创建MADD指令: MADD r0, r1, r2, r3
                    Utils::Debug::debug("准备创建MADD指令，addDst寄存器ID: " + std::to_string(static_cast<int>(addDst.getValue())));

                    auto maddInst = std::make_unique<ARMInstruction>(ARMInstrType::MADD);
                    maddInst->addOperand(addDst);   // r0 (目标)
                    maddInst->addOperand(mulSrc1);  // r1 (第一个乘数)
                    maddInst->addOperand(mulSrc2);  // r2 (第二个乘数)
                    maddInst->addOperand(addSrc2);  // r3 (累加器)

                    // 替换两条指令为一条MADD指令
                    // 新策略：先插入MADD指令，再删除原有指令，避免寄存器映射问题
                    bb->insertInstruction(i, std::move(maddInst)); // 先在原MUL位置插入MADD指令
                    bb->removeInstruction(i + 2); // 删除ADD指令（现在在i+2位置）
                    bb->removeInstruction(i + 1); // 删除MUL指令（现在在i+1位置）

                    // 使用已插入的MADD指令进行调试输出
                    auto* insertedMaddInst = static_cast<ARMInstruction*>(bb->getInstructions()[i].get());
                    const auto& maddOp0 = insertedMaddInst->getOperand(0); // 目标寄存器
                    const auto& maddOp1 = insertedMaddInst->getOperand(1); // 第一个乘数
                    const auto& maddOp2 = insertedMaddInst->getOperand(2); // 第二个乘数
                    const auto& maddOp3 = insertedMaddInst->getOperand(3); // 累加器
                    Utils::Debug::debug(std::string("ARMPreRegAllocInstructionCombining: 生成MADD指令 (模式1) ") +
                                      "MUL + ADD -> MADD r" + std::to_string(static_cast<int>(maddOp0.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp2.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp3.getValue())));

                    changed = true;

                    // 重新检查当前位置
                    i--;
                    continue;
                }
            }

            // 模式2: MUL rx, r1, r2; ADD r0, r3, rx -> MADD r0, r1, r2, r3
            if (addSrc2.getValue() == mulDst.getValue()) {
                // 检查MUL的目标寄存器在ADD之后是否还被使用
                if (!isRegisterUsedAfter(bb, i + 2, mulDst.getValue())) {

                    Utils::Debug::debug(std::string("发现MADD模式2: ") +
                                      "MUL r" + std::to_string(static_cast<int>(mulDst.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(mulSrc1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(mulSrc2.getValue())) +
                                      "; ADD r" + std::to_string(static_cast<int>(addDst.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(addSrc1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(addSrc2.getValue())));

                    Utils::Debug::debug("准备创建MADD指令，addDst寄存器ID: " + std::to_string(static_cast<int>(addDst.getValue())));

                    // 创建MADD指令: MADD r0, r1, r2, r3
                    auto maddInst = std::make_unique<ARMInstruction>(ARMInstrType::MADD);
                    maddInst->addOperand(addDst);   // r0 (目标)
                    maddInst->addOperand(mulSrc1);  // r1 (第一个乘数)
                    maddInst->addOperand(mulSrc2);  // r2 (第二个乘数)
                    maddInst->addOperand(addSrc1);  // r3 (累加器)

                    bb->insertInstruction(i, std::move(maddInst)); // 先在原MUL位置插入MADD指令
                    bb->removeInstruction(i + 2); // 删除ADD指令（现在在i+2位置）
                    bb->removeInstruction(i + 1); // 删除MUL指令（现在在i+1位置）

                    // 使用已插入的MADD指令进行调试输出
                    auto* insertedMaddInst = static_cast<ARMInstruction*>(bb->getInstructions()[i].get());
                    const auto& maddOp0 = insertedMaddInst->getOperand(0); // 目标寄存器
                    const auto& maddOp1 = insertedMaddInst->getOperand(1); // 第一个乘数
                    const auto& maddOp2 = insertedMaddInst->getOperand(2); // 第二个乘数
                    const auto& maddOp3 = insertedMaddInst->getOperand(3); // 累加器
                    Utils::Debug::debug(std::string("ARMPreRegAllocInstructionCombining: 生成MADD指令 (模式2) ") +
                                      "MUL + ADD -> MADD r" + std::to_string(static_cast<int>(maddOp0.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp1.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp2.getValue())) +
                                      ", r" + std::to_string(static_cast<int>(maddOp3.getValue())));

                    changed = true;
                    // 重新检查当前位置
                    i--;
                    continue;
                }
            }
        }

        // 新增：识别 MUL + LOAD + ADD 模式并优化为 LOAD + MADD
        if (i + 2 < bb->getInstructions().size()) {
            auto* mulInst = static_cast<ARMInstruction*>(bb->getInstructions()[i].get());
            auto* loadInst = static_cast<ARMInstruction*>(bb->getInstructions()[i + 1].get());
            auto* addInst = static_cast<ARMInstruction*>(bb->getInstructions()[i + 2].get());

            if (mulInst->getType() == ARMInstrType::MUL &&
                loadInst->getType() == ARMInstrType::LDR &&
                addInst->getType() == ARMInstrType::ADD) {

                // 获取操作数
                const auto& mulDst = mulInst->getOperand(0);   // MUL的目标寄存器
                const auto& mulSrc1 = mulInst->getOperand(1);  // MUL的第一个源寄存器
                const auto& mulSrc2 = mulInst->getOperand(2);  // MUL的第二个源寄存器

                const auto& loadDst = loadInst->getOperand(0); // LOAD的目标寄存器

                const auto& addDst = addInst->getOperand(0);   // ADD的目标寄存器
                const auto& addSrc1 = addInst->getOperand(1);  // ADD的第一个源寄存器
                const auto& addSrc2 = addInst->getOperand(2);  // ADD的第二个源寄存器

                // 检查模式：ADD dst, mulResult, loadResult 或 ADD dst, loadResult, mulResult
                bool isPattern1 = (addSrc1.getValue() == mulDst.getValue() && addSrc2.getValue() == loadDst.getValue());
                bool isPattern2 = (addSrc1.getValue() == loadDst.getValue() && addSrc2.getValue() == mulDst.getValue());

                if (isPattern1 || isPattern2) {
                    // 检查寄存器类型一致性（都是32位或都是64位）
                    if (mulSrc1.getType() == mulSrc2.getType() &&
                        mulSrc1.getType() == loadDst.getType() &&
                        mulSrc1.getType() == addDst.getType()) {

                        // 检查是否有扩展操作符（MADD不支持扩展操作符）
                        if (mulInst->getNumOperands() == 3 && addInst->getNumOperands() == 3) {

                            Utils::Debug::debug("ARMPreRegAllocInstructionCombining: 找到MUL+LOAD+ADD模式，优化为LOAD+MADD");

                            // 创建新的LOAD指令（复制原LOAD指令）
                            auto newLoadInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                            newLoadInst->addOperand(loadInst->getOperand(0)); // 目标寄存器
                            newLoadInst->addOperand(loadInst->getOperand(1)); // 源地址

                            // 创建MADD指令: MADD dst, mulSrc1, mulSrc2, loadDst
                            auto maddInst = std::make_unique<ARMInstruction>(ARMInstrType::MADD);
                            maddInst->addOperand(addDst);   // 目标寄存器
                            maddInst->addOperand(mulSrc1);  // 第一个乘数
                            maddInst->addOperand(mulSrc2);  // 第二个乘数
                            maddInst->addOperand(loadDst);  // 累加器（LOAD的结果）

                            // 使用实际MADD指令的操作数值进行调试输出
                            const auto& maddOp0 = maddInst->getOperand(0); // 目标寄存器
                            const auto& maddOp1 = maddInst->getOperand(1); // 第一个乘数
                            const auto& maddOp2 = maddInst->getOperand(2); // 第二个乘数
                            const auto& maddOp3 = maddInst->getOperand(3); // 累加器
                            Utils::Debug::debug(std::string("ARMPreRegAllocInstructionCombining: 生成MADD指令 (MUL+LOAD+ADD模式) ") +
                                              "MUL+LOAD+ADD -> LOAD+MADD r" + std::to_string(static_cast<int>(maddOp0.getValue())) +
                                              ", r" + std::to_string(static_cast<int>(maddOp1.getValue())) +
                                              ", r" + std::to_string(static_cast<int>(maddOp2.getValue())) +
                                              ", r" + std::to_string(static_cast<int>(maddOp3.getValue())));

                            // 替换三条指令为两条指令：LOAD + MADD
                            bb->insertInstruction(i, std::move(newLoadInst));     // 插入新LOAD指令
                            bb->insertInstruction(i + 1, std::move(maddInst));    // 插入MADD指令
                            bb->removeInstruction(i + 4); // 删除原ADD指令（现在在i+4位置）
                            bb->removeInstruction(i + 3); // 删除原LOAD指令（现在在i+3位置）
                            bb->removeInstruction(i + 2); // 删除原MUL指令（现在在i+2位置）

                            changed = true;
                            break; // 找到一个优化后跳出内层循环
                        }
                    }
                }
            }
        }
    }

    return changed;
}

bool ARMPreRegAllocInstructionCombining::isRegisterUsedAfter(ARMBasicBlock* bb, size_t startIndex, int regId) {
    if (!bb || startIndex >= bb->getInstructions().size()) {
        return false;
    }

    // 检查从startIndex开始的当前基本块内的后续指令
    for (size_t i = startIndex; i < bb->getInstructions().size(); i++) {
        auto& inst = bb->getInstructions()[i];
        if (!inst) {
            continue;
        }

        auto* armInst = static_cast<ARMInstruction*>(inst.get());

        // 检查指令是否使用了该寄存器（作为源操作数）
        // 注意：我们需要区分def和use，只关心use
        for (size_t j = 0; j < armInst->getNumOperands(); j++) {
            const auto& operand = armInst->getOperand(j);
            if (operand.isRegister() && operand.getValue() == regId) {
                // 对于大多数指令，第一个操作数是目标（def），其他是源（use）
                // 但这个简化的分析可能不够精确
                if (j == 0) {
                    // 如果寄存器被重新定义，那么之前的值就不再需要了
                    // 但为了安全起见，我们仍然认为它被"使用"了
                    return true;
                } else {
                    // 寄存器作为源操作数被使用
                    return true;
                }
            }
        }
    }

    // 检查后继基本块（保守策略：如果有后继块，就认为寄存器可能被使用）
    const auto& successors = bb->getSuccessors();
    if (!successors.empty()) {
        // 为了安全起见，如果有后继基本块，我们保守地认为寄存器可能被使用
        // 这是一个简化的策略，避免复杂的跨基本块分析
        return true;
    }

    return false;
}

} // namespace ARM
} // namespace Target
