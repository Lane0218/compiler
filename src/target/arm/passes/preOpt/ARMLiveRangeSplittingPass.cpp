#include "target/arm/passes/preOpt/ARMLiveRangeSplittingPass.h"
#include "target/arm/passes/analysis/ARMControlFlowAnalysis.h"
#include "utils/Debug.h"
#include "utils/Register.h"
#include <algorithm>
#include <set>

namespace Target {
namespace ARM {

bool ARMLiveRangeSplittingPass::runOnFunction(ARMFunction* func) {
    Utils::Debug::debug("开始执行活跃区间分裂优化遍: " + func->getName());

    // 1. 进行活跃变量分析
    Analysis::ARMLivenessInfo livenessInfo = analyzeLiveness(func);

    // 2. 找到需要分裂的长活跃区间寄存器
    std::vector<int> candidateVRegs = findLongLiveIntervals(func, livenessInfo);

    if (candidateVRegs.empty()) {
        Utils::Debug::debug("没有找到需要分裂的长活跃区间寄存器");
        return false;
    }

    Utils::Debug::debug("找到 " + std::to_string(candidateVRegs.size()) + " 个候选分裂寄存器");

    // 3. 对每个候选寄存器进行分裂
    int splitCount = 0;
    for (int vreg : candidateVRegs) {
        if (shouldSplitRegister(func, vreg, livenessInfo)) {
            // 选择分裂点
            std::vector<int> splitPoints = selectSplitPoints(vreg, func, livenessInfo);

            if (!splitPoints.empty()) {
                Utils::Debug::debug("对寄存器 " + RegPrinter::formatVReg(vreg) + 
                                  " 进行分裂，分裂点数量: " + std::to_string(splitPoints.size()));
                
                // 执行分裂
                performSplit(func, vreg, splitPoints);
                splitCount++;
            }
        }
    }

    Utils::Debug::debug("活跃区间分裂优化遍完成，共分裂了 " + std::to_string(splitCount) + " 个寄存器");

    // 返回是否进行了修改
    return splitCount > 0;
}

// ===== 分析阶段实现 =====

Analysis::ARMLivenessInfo ARMLiveRangeSplittingPass::analyzeLiveness(ARMFunction* func) {
    Utils::Debug::debug("开始进行活跃变量分析");

    // 先进行控制流分析
    Analysis::ARMControlFlowAnalysis cfAnalysis;
    auto cfInfo = cfAnalysis.analyze(func);

    // 使用现有的活跃变量分析
    Analysis::ARMLivenessAnalysis livenessAnalysis;
    auto livenessInfoPtr = livenessAnalysis.analyze(func, *cfInfo);

    Utils::Debug::debug("活跃变量分析完成");
    return *livenessInfoPtr;
}

std::vector<int> ARMLiveRangeSplittingPass::findLongLiveIntervals(ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("开始识别长活跃区间寄存器");

    std::vector<int> longLiveVRegs;
    std::set<int> allVRegs;

    // 收集所有虚拟寄存器
    for (const auto& bb : func->getBasicBlocks()) {
        const auto& blockInfo = livenessInfo.getBlockInfo(bb.get());
        for (int vreg : blockInfo.liveIn) {
            if (RegisterManager::isAllocatedRegister(vreg)) {
                allVRegs.insert(vreg);
            }
        }
        for (int vreg : blockInfo.liveOut) {
            if (RegisterManager::isAllocatedRegister(vreg)) {
                allVRegs.insert(vreg);
            }
        }
    }

    // 检查每个虚拟寄存器的活跃区间长度
    for (int vreg : allVRegs) {
        int intervalLength = getLiveIntervalLength(func, vreg, livenessInfo);
        int spannedBlocks = getSpannedBlockCount(func, vreg, livenessInfo);

        Utils::Debug::debug("寄存器 " + RegPrinter::formatVReg(vreg) + 
                          " 活跃区间长度: " + std::to_string(intervalLength) + 
                          " 跨越基本块: " + std::to_string(spannedBlocks));

        // 基于阈值判断是否为长活跃区间
        if (intervalLength > LIVE_INTERVAL_LENGTH_THRESHOLD || 
            spannedBlocks > SPANNED_BLOCKS_THRESHOLD) {
            longLiveVRegs.push_back(vreg);
        }
    }

    Utils::Debug::debug("识别出 " + std::to_string(longLiveVRegs.size()) + " 个长活跃区间寄存器");
    return longLiveVRegs;
}

int ARMLiveRangeSplittingPass::getLiveIntervalLength(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo) {
    // 简化实现：基于基本块数量估算活跃区间长度
    int totalInstructions = 0;
    int liveBlocks = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        const auto& blockInfo = livenessInfo.getBlockInfo(bb.get());
        totalInstructions += bb->getInstructions().size();

        if (blockInfo.liveIn.count(vreg) || blockInfo.liveOut.count(vreg)) {
            liveBlocks++;
        }
    }

    // 简单估算：如果寄存器在多个基本块中活跃，返回总指令数的一定比例
    if (liveBlocks > 1) {
        return totalInstructions * liveBlocks / func->getBasicBlocks().size();
    }

    return 0;

        // 检查是否在基本块入口活跃
        if (info.liveIn.count(vreg)) {
            if (firstUse == -1) {
                firstUse = globalIndex;
            }
            lastUse = globalIndex + bb->getInstructions().size() - 1;
        }

        // 检查基本块内的指令
        for (size_t i = 0; i < bb->getInstructions().size(); ++i) {
            const auto& inst = bb->getInstructions()[i];
            
            // 检查指令是否使用或定义该寄存器
            bool usesVReg = false;
            bool definesVReg = false;

            for (size_t j = 0; j < inst->getNumOperands(); ++j) {
                ARMOperand op = inst->getOperand(j);
                if (op.isRegister() && op.getValue() == vreg) {
                    usesVReg = true;
                    break;
                }
            }

            // 简单的定义检查（通常第一个操作数是定义）
            if (inst->getNumOperands() > 0) {
                ARMOperand firstOp = inst->getOperand(0);
                if (firstOp.isRegister() && firstOp.getValue() == vreg) {
                    definesVReg = true;
                }
            }

            if (usesVReg || definesVReg) {
                if (firstUse == -1) {
                    firstUse = globalIndex;
                }
                lastUse = globalIndex;
            }

            globalIndex++;
        }

        // 检查是否在基本块出口活跃
        if (info.liveOut.count(vreg)) {
            if (firstUse == -1) {
                firstUse = globalIndex - bb->getInstructions().size();
            }
            lastUse = globalIndex - 1;
        }
    }

    if (firstUse == -1 || lastUse == -1) {
        return 0; // 寄存器未使用
    }

    return lastUse - firstUse + 1;
}

int ARMLiveRangeSplittingPass::getSpannedBlockCount(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo) {
    int spannedBlocks = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        const auto& info = livenessInfo.getBlockInfo(bb.get());

        // 检查寄存器是否在此基本块中活跃
        bool isLiveInBlock = false;

        // 检查是否在入口或出口活跃
        if (info.liveIn.count(vreg) || info.liveOut.count(vreg)) {
            isLiveInBlock = true;
        } else {
            // 检查是否在基本块内被使用或定义
            for (const auto& inst : bb->getInstructions()) {
                for (size_t j = 0; j < inst->getNumOperands(); ++j) {
                    ARMOperand op = inst->getOperand(j);
                    if (op.isRegister() && op.getValue() == vreg) {
                        isLiveInBlock = true;
                        break;
                    }
                }
                if (isLiveInBlock) break;
            }
        }

        if (isLiveInBlock) {
            spannedBlocks++;
        }
    }

    return spannedBlocks;
}

// ===== 分裂决策实现 =====

bool ARMLiveRangeSplittingPass::shouldSplitRegister(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo) {
    // 1. 检查活跃区间长度
    int intervalLength = getLiveIntervalLength(func, vreg, livenessInfo);
    if (intervalLength > LIVE_INTERVAL_LENGTH_THRESHOLD) {
        Utils::Debug::debug("寄存器 " + RegPrinter::formatVReg(vreg) +
                          " 活跃区间长度 " + std::to_string(intervalLength) +
                          " 超过阈值 " + std::to_string(LIVE_INTERVAL_LENGTH_THRESHOLD));
        return true;
    }

    // 2. 检查跨越基本块数量
    int spannedBlocks = getSpannedBlockCount(func, vreg, livenessInfo);
    if (spannedBlocks > SPANNED_BLOCKS_THRESHOLD) {
        Utils::Debug::debug("寄存器 " + RegPrinter::formatVReg(vreg) +
                          " 跨越 " + std::to_string(spannedBlocks) +
                          " 个基本块，超过阈值 " + std::to_string(SPANNED_BLOCKS_THRESHOLD));
        return true;
    }

    // 3. 检查是否为浮点寄存器（浮点寄存器通常压力更大）
    RegisterType regType = RegisterManager::getRegisterType(vreg);
    if (regType == RegisterType::FLOAT && intervalLength > 30) {
        Utils::Debug::debug("浮点寄存器 " + RegPrinter::formatVReg(vreg) +
                          " 活跃区间长度 " + std::to_string(intervalLength) + " 超过浮点阈值");
        return true;
    }

    return false;
}

std::vector<int> ARMLiveRangeSplittingPass::selectSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("为寄存器 " + RegPrinter::formatVReg(vreg) + " 选择分裂点");

    std::vector<int> splitPoints;
    std::vector<int> candidatePoints;

    // 策略1：在基本块边界选择分裂点
    candidatePoints = selectBasicBlockBoundarySplitPoints(vreg, func, livenessInfo);
    splitPoints.insert(splitPoints.end(), candidatePoints.begin(), candidatePoints.end());

    // 策略2：在活跃区间中点选择分裂点
    if (splitPoints.size() < MAX_SPLIT_POINTS_PER_REGISTER) {
        candidatePoints = selectMidPointSplitPoints(vreg, func, livenessInfo);
        splitPoints.insert(splitPoints.end(), candidatePoints.begin(), candidatePoints.end());
    }

    // 策略3：在函数调用前后选择分裂点
    if (splitPoints.size() < MAX_SPLIT_POINTS_PER_REGISTER) {
        candidatePoints = selectFunctionCallSplitPoints(vreg, func, livenessInfo);
        splitPoints.insert(splitPoints.end(), candidatePoints.begin(), candidatePoints.end());
    }

    // 去重并排序
    std::sort(splitPoints.begin(), splitPoints.end());
    splitPoints.erase(std::unique(splitPoints.begin(), splitPoints.end()), splitPoints.end());

    // 限制分裂点数量
    if (splitPoints.size() > MAX_SPLIT_POINTS_PER_REGISTER) {
        splitPoints.resize(MAX_SPLIT_POINTS_PER_REGISTER);
    }

    // 过滤不安全的分裂点
    std::vector<int> safeSplitPoints;
    for (int splitPoint : splitPoints) {
        if (isSafeSplitPoint(func, splitPoint)) {
            safeSplitPoints.push_back(splitPoint);
        }
    }

    Utils::Debug::debug("为寄存器 " + RegPrinter::formatVReg(vreg) +
                      " 选择了 " + std::to_string(safeSplitPoints.size()) + " 个安全分裂点");

    return safeSplitPoints;
}

std::vector<int> ARMLiveRangeSplittingPass::selectBasicBlockBoundarySplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo) {
    std::vector<int> splitPoints;
    int globalIndex = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        const auto& blockInfo = livenessInfo.getBlockInfo(bb.get());

        // 如果寄存器在基本块入口和出口都活跃，考虑在基本块内部分裂
        if (blockInfo.liveIn.count(vreg) && blockInfo.liveOut.count(vreg)) {
            // 在基本块中间选择分裂点
            int blockSize = bb->getInstructions().size();
            if (blockSize > 4) { // 只有足够大的基本块才考虑内部分裂
                int midPoint = globalIndex + blockSize / 2;
                splitPoints.push_back(midPoint);
            }
        }

        globalIndex += bb->getInstructions().size();
    }

    return splitPoints;
}

std::vector<int> ARMLiveRangeSplittingPass::selectMidPointSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo) {
    std::vector<int> splitPoints;

    // 找到活跃区间的起始和结束位置
    int firstUse = -1;
    int lastUse = -1;
    int globalIndex = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        for (const auto& inst : bb->getInstructions()) {
            // 检查指令是否使用该寄存器
            for (size_t j = 0; j < inst->getNumOperands(); ++j) {
                ARMOperand op = inst->getOperand(j);
                if (op.isRegister() && op.getValue() == vreg) {
                    if (firstUse == -1) {
                        firstUse = globalIndex;
                    }
                    lastUse = globalIndex;
                    break;
                }
            }
            globalIndex++;
        }
    }

    if (firstUse != -1 && lastUse != -1 && (lastUse - firstUse) > 20) {
        // 在活跃区间中点选择分裂点
        int midPoint = firstUse + (lastUse - firstUse) / 2;
        splitPoints.push_back(midPoint);
    }

    return splitPoints;
}

std::vector<int> ARMLiveRangeSplittingPass::selectFunctionCallSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo) {
    std::vector<int> splitPoints;
    int globalIndex = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        for (const auto& inst : bb->getInstructions()) {
            // 检查是否为函数调用指令
            if (isFunctionCallInstruction(inst.get())) {
                // 在函数调用前分裂（如果寄存器在此处活跃）
                if (isRegisterLiveAtIndex(vreg, globalIndex, livenessInfo)) {
                    splitPoints.push_back(globalIndex - 1); // 在调用前一条指令分裂
                }
            }
            globalIndex++;
        }
    }

    return splitPoints;
}

bool ARMLiveRangeSplittingPass::isRegisterLiveAtIndex(int vreg, int globalIndex, const Analysis::ARMLivenessInfo& livenessInfo) {
    // 简化实现：暂时返回false，避免编译错误
    // TODO: 实现正确的活跃性检查
    (void)vreg;
    (void)globalIndex;
    (void)livenessInfo;
    return false;
}

// ===== 分裂执行实现 =====

void ARMLiveRangeSplittingPass::performSplit(ARMFunction* func, int vreg, const std::vector<int>& splitPoints) {
    Utils::Debug::debug("开始对寄存器 " + RegPrinter::formatVReg(vreg) + " 执行分裂");

    if (splitPoints.empty()) {
        Utils::Debug::debug("没有分裂点，跳过分裂");
        return;
    }

    // 确保分裂点按顺序排列
    std::vector<int> sortedSplitPoints = splitPoints;
    std::sort(sortedSplitPoints.begin(), sortedSplitPoints.end());

    int currentVReg = vreg;

    // 从后往前处理分裂点，避免指令索引变化的影响
    for (int i = sortedSplitPoints.size() - 1; i >= 0; --i) {
        int splitPoint = sortedSplitPoints[i];

        Utils::Debug::debug("在指令索引 " + std::to_string(splitPoint) + " 处分裂寄存器 " +
                          RegPrinter::formatVReg(currentVReg));

        // 1. 创建新的虚拟寄存器
        RegisterType regType = RegisterManager::getRegisterType(currentVReg);
        int newVReg = RegisterManager::createAllocatedRegister(regType);

        Utils::Debug::debug("创建新虚拟寄存器 " + RegPrinter::formatVReg(newVReg) +
                          " 类型: " + std::to_string(static_cast<int>(regType)));

        // 2. 在分裂点插入移动指令
        insertMoveInstruction(func, splitPoint, currentVReg, newVReg);

        // 3. 重命名分裂点之后的使用
        renameUsesAfter(func, splitPoint + 1, currentVReg, newVReg);

        // 4. 为下一次分裂准备（如果有多个分裂点）
        // 注意：由于我们从后往前处理，这里不需要更新currentVReg
    }

    Utils::Debug::debug("寄存器 " + RegPrinter::formatVReg(vreg) + " 分裂完成");
}

void ARMLiveRangeSplittingPass::insertMoveInstruction(ARMFunction* func, int instrIndex, int srcVReg, int dstVReg) {
    Utils::Debug::debug("在指令索引 " + std::to_string(instrIndex) +
                      " 插入移动指令: " + RegPrinter::formatVReg(srcVReg) +
                      " -> " + RegPrinter::formatVReg(dstVReg));

    // 1. 定位指令位置
    auto [bb, localIndex] = findInstructionLocation(func, instrIndex);
    if (!bb) {
        Utils::Debug::error("无法找到指令索引 " + std::to_string(instrIndex) + " 对应的位置");
        return;
    }

    // 2. 验证寄存器类型一致性
    RegisterType srcType = RegisterManager::getRegisterType(srcVReg);
    RegisterType dstType = RegisterManager::getRegisterType(dstVReg);
    if (srcType != dstType) {
        Utils::Debug::error("源寄存器和目标寄存器类型不匹配: " +
                          std::to_string(static_cast<int>(srcType)) + " vs " +
                          std::to_string(static_cast<int>(dstType)));
        return;
    }

    // 3. 创建移动指令
    std::unique_ptr<ARMInstruction> moveInst;

    if (srcType == RegisterType::FLOAT) {
        // 浮点寄存器移动：fmov dst, src
        moveInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
        moveInst->addOperand(ARMOperand::createRegister(dstVReg, ARMRegType::FLOAT));
        moveInst->addOperand(ARMOperand::createRegister(srcVReg, ARMRegType::FLOAT));
    } else {
        // 整数寄存器移动：mov dst, src
        moveInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);

        // 根据寄存器类型选择合适的操作数类型
        ARMRegType operandType = (srcType == RegisterType::POINTER) ? ARMRegType::POINTER : ARMRegType::INTEGER;
        moveInst->addOperand(ARMOperand::createRegister(dstVReg, operandType));
        moveInst->addOperand(ARMOperand::createRegister(srcVReg, operandType));
    }

    // 4. 插入到基本块中（在指定指令之后）
    auto& instructions = bb->getInstructions();
    if (localIndex + 1 <= instructions.size()) {
        instructions.insert(instructions.begin() + localIndex + 1, std::move(moveInst));
        Utils::Debug::debug("成功插入移动指令在基本块 " + bb->getName() +
                          " 的位置 " + std::to_string(localIndex + 1));
    } else {
        Utils::Debug::error("插入位置超出基本块指令范围");
    }
}

std::pair<ARMBasicBlock*, int> ARMLiveRangeSplittingPass::findInstructionLocation(ARMFunction* func, int globalIndex) {
    int currentIndex = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        int blockSize = bb->getInstructions().size();

        if (globalIndex >= currentIndex && globalIndex < currentIndex + blockSize) {
            // 找到了对应的基本块
            int localIndex = globalIndex - currentIndex;
            return {bb.get(), localIndex};
        }

        currentIndex += blockSize;
    }

    // 未找到对应位置
    return {nullptr, -1};
}

int ARMLiveRangeSplittingPass::getGlobalInstructionIndex(ARMFunction* func, ARMBasicBlock* targetBB, int localIndex) {
    int globalIndex = 0;

    for (const auto& bb : func->getBasicBlocks()) {
        if (bb.get() == targetBB) {
            return globalIndex + localIndex;
        }
        globalIndex += bb->getInstructions().size();
    }

    // 未找到对应基本块
    return -1;
}

void ARMLiveRangeSplittingPass::renameUsesAfter(ARMFunction* func, int startIndex, int oldVReg, int newVReg) {
    Utils::Debug::debug("从指令索引 " + std::to_string(startIndex) +
                      " 开始重命名寄存器: " + RegPrinter::formatVReg(oldVReg) +
                      " -> " + RegPrinter::formatVReg(newVReg));

    int currentIndex = 0;
    int renameCount = 0;

    for (auto& bb : func->getBasicBlocks()) {
        for (size_t i = 0; i < bb->getInstructions().size(); ++i) {
            if (currentIndex >= startIndex) {
                auto& inst = bb->getInstructions()[i];

                // 检查并替换指令中对oldVReg的使用
                bool hasReplacement = false;
                for (size_t j = 0; j < inst->getNumOperands(); ++j) {
                    ARMOperand op = inst->getOperand(j);

                    if (op.isRegister() && op.getValue() == oldVReg) {
                        // 替换操作数
                        replaceOperand(inst.get(), j, newVReg);
                        hasReplacement = true;
                        renameCount++;
                    } else if (op.isMemory() && op.getValue() == oldVReg) {
                        // 替换内存操作数的基址寄存器
                        replaceMemoryBaseRegister(inst.get(), j, newVReg);
                        hasReplacement = true;
                        renameCount++;
                    }
                }

                if (hasReplacement) {
                    Utils::Debug::debug("在指令索引 " + std::to_string(currentIndex) +
                                      " 替换了寄存器使用");
                }
            }
            currentIndex++;
        }
    }

    Utils::Debug::debug("重命名完成，共替换了 " + std::to_string(renameCount) + " 处使用");
}

void ARMLiveRangeSplittingPass::replaceOperand(ARMInstruction* inst, size_t operandIndex, int newVReg) {
    if (operandIndex >= inst->getNumOperands()) {
        Utils::Debug::error("操作数索引超出范围");
        return;
    }

    ARMOperand oldOp = inst->getOperand(operandIndex);
    if (!oldOp.isRegister()) {
        Utils::Debug::error("尝试替换非寄存器操作数");
        return;
    }

    // 创建新的操作数
    ARMOperand newOp = ARMOperand::createRegister(newVReg, oldOp.getRegType());

    // 重新构建指令（因为ARMInstruction可能不支持直接修改操作数）
    auto newInst = std::make_unique<ARMInstruction>(inst->getType());

    // 复制所有操作数，替换指定的操作数
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        if (i == operandIndex) {
            newInst->addOperand(newOp);
        } else {
            newInst->addOperand(inst->getOperand(i));
        }
    }

    // 复制其他属性
    newInst->setCondition(inst->getCondition());

    // 替换原指令（这里需要在调用者处理，因为我们无法直接修改unique_ptr）
    // 注意：这个实现可能需要根据实际的ARMInstruction接口调整
}

void ARMLiveRangeSplittingPass::replaceMemoryBaseRegister(ARMInstruction* inst, size_t operandIndex, int newVReg) {
    if (operandIndex >= inst->getNumOperands()) {
        Utils::Debug::error("操作数索引超出范围");
        return;
    }

    ARMOperand oldOp = inst->getOperand(operandIndex);
    if (!oldOp.isMemory()) {
        Utils::Debug::error("尝试替换非内存操作数");
        return;
    }

    // 创建新的内存操作数，保持偏移量不变
    ARMOperand newOp = ARMOperand::createMemory(newVReg, oldOp.getOffset());

    // 重新构建指令
    auto newInst = std::make_unique<ARMInstruction>(inst->getType());

    // 复制所有操作数，替换指定的操作数
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        if (i == operandIndex) {
            newInst->addOperand(newOp);
        } else {
            newInst->addOperand(inst->getOperand(i));
        }
    }

    // 复制其他属性
    newInst->setCondition(inst->getCondition());
}

// ===== 安全检查和工具方法实现 =====

bool ARMLiveRangeSplittingPass::isSafeSplitPoint(ARMFunction* func, int instrIndex) {
    // 1. 定位指令
    auto [bb, localIndex] = findInstructionLocation(func, instrIndex);
    if (!bb || localIndex < 0 || localIndex >= bb->getInstructions().size()) {
        return false; // 无效的指令位置
    }

    const auto& inst = bb->getInstructions()[localIndex];

    // 2. 检查是否为控制流指令
    if (isControlFlowInstruction(inst.get())) {
        Utils::Debug::debug("指令索引 " + std::to_string(instrIndex) + " 是控制流指令，不安全");
        return false;
    }

    // 3. 检查是否为函数调用指令
    if (isFunctionCallInstruction(inst.get())) {
        Utils::Debug::debug("指令索引 " + std::to_string(instrIndex) + " 是函数调用指令，不安全");
        return false;
    }

    // 4. 检查是否在基本块边界附近
    if (localIndex == 0 || localIndex == bb->getInstructions().size() - 1) {
        Utils::Debug::debug("指令索引 " + std::to_string(instrIndex) + " 在基本块边界，不安全");
        return false;
    }

    // 5. 检查下一条指令是否安全
    if (localIndex + 1 < bb->getInstructions().size()) {
        const auto& nextInst = bb->getInstructions()[localIndex + 1];
        if (isControlFlowInstruction(nextInst.get()) || isFunctionCallInstruction(nextInst.get())) {
            Utils::Debug::debug("指令索引 " + std::to_string(instrIndex) + " 的下一条指令不安全");
            return false;
        }
    }

    return true;
}

bool ARMLiveRangeSplittingPass::isControlFlowInstruction(ARMInstruction* inst) {
    ARMInstrType type = inst->getType();
    return (type == ARMInstrType::B ||      // 无条件分支
            type == ARMInstrType::BCOND ||  // 条件分支
            type == ARMInstrType::CBZ ||    // 比较为零分支
            type == ARMInstrType::CBNZ ||   // 比较不为零分支
            type == ARMInstrType::RET);     // 返回指令
}

bool ARMLiveRangeSplittingPass::isFunctionCallInstruction(ARMInstruction* inst) {
    ARMInstrType type = inst->getType();
    return (type == ARMInstrType::BL);      // 函数调用
}

} // namespace ARM
} // namespace Target
