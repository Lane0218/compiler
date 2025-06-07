// #include "target/arm/ARMInstrSelect.h"
// #include "target/arm/ARMInstructionSet.h"
// #include "target/arm/ARMRegisterInfo.h"
// #include "utils/Debug.h"
// #include <cassert>

// namespace Target {
// namespace ARM {

// ARMInstrSelect::ARMInstrSelect() {
//     // 初始化指令选择器
// }

// bool ARMInstrSelect::runOnModule(MIR::MachineModule* module) {
//     Utils::Debug::info("开始对模块进行ARM指令选择");
//     bool changed = false;
    
//     // 对模块中的每个函数执行指令选择
//     for (auto& function : module->getFunctions()) {
//         changed |= runOnFunction(function.get());
//     }
    
//     Utils::Debug::info("ARM指令选择完成");
//     return changed;
// }

// bool ARMInstrSelect::runOnFunction(MIR::MachineFunction* function) {
//     Utils::Debug::info("对函数 " + function->getName() + " 进行ARM指令选择");
//     bool changed = false;
    
//     // 对函数中的每个基本块执行指令选择
//     for (auto& block : function->getBasicBlocks()) {
//         changed |= runOnBasicBlock(block.get());
//     }
    
//     return changed;
// }

// bool ARMInstrSelect::runOnBasicBlock(MIR::MachineBasicBlock* block) {
//     bool changed = false;
    
//     // 遍历基本块中的每条指令
//     for (auto iter = block->begin(); iter != block->end();) {
//         MIR::MachineInstruction* inst = *iter;
        
//         // 根据指令类型选择相应的处理函数
//         bool success = false;
//         switch (inst->getOpcode()) {
//             case MIR::MachineInstruction::LOAD:
//                 success = selectLoad(inst);
//                 break;
//             case MIR::MachineInstruction::STORE:
//                 success = selectStore(inst);
//                 break;
//             case MIR::MachineInstruction::ADD:
//             case MIR::MachineInstruction::SUB:
//             case MIR::MachineInstruction::MUL:
//             case MIR::MachineInstruction::DIV:
//             case MIR::MachineInstruction::MOD:
//             case MIR::MachineInstruction::AND:
//             case MIR::MachineInstruction::OR:
//             case MIR::MachineInstruction::XOR:
//             case MIR::MachineInstruction::SHL:
//             case MIR::MachineInstruction::SHR:
//                 success = selectBinaryOp(inst);
//                 break;
//             case MIR::MachineInstruction::CMP:
//                 success = selectCmp(inst);
//                 break;
//             case MIR::MachineInstruction::BR:
//             case MIR::MachineInstruction::BEQ:
//             case MIR::MachineInstruction::BNE:
//             case MIR::MachineInstruction::BGT:
//             case MIR::MachineInstruction::BGE:
//             case MIR::MachineInstruction::BLT:
//             case MIR::MachineInstruction::BLE:
//                 success = selectBranch(inst);
//                 break;
//             case MIR::MachineInstruction::CALL:
//                 success = selectCall(inst);
//                 break;
//             case MIR::MachineInstruction::RET:
//                 success = selectReturn(inst);
//                 break;
//             default:
//                 // 对于未处理的指令类型，保持不变
//                 Utils::Debug::warning("未处理的指令类型: " + std::to_string(inst->getOpcode()));
//                 ++iter;
//                 continue;
//         }
        
//         if (success) {
//             changed = true;
//             // 指令已被替换，迭代器已在选择函数中更新
//         } else {
//             Utils::Debug::error("指令选择失败: " + inst->toString());
//             ++iter;
//         }
//     }
    
//     return changed;
// }

// bool ARMInstrSelect::selectLoad(MIR::MachineInstruction* inst) {
//     // TODO: 实现加载指令的选择
//     Utils::Debug::warning("加载指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectStore(MIR::MachineInstruction* inst) {
//     // TODO: 实现存储指令的选择
//     Utils::Debug::warning("存储指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectBinaryOp(MIR::MachineInstruction* inst) {
//     // TODO: 实现二元运算指令的选择
//     Utils::Debug::warning("二元运算指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectCmp(MIR::MachineInstruction* inst) {
//     // TODO: 实现比较指令的选择
//     Utils::Debug::warning("比较指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectBranch(MIR::MachineInstruction* inst) {
//     // TODO: 实现分支指令的选择
//     Utils::Debug::warning("分支指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectCall(MIR::MachineInstruction* inst) {
//     // TODO: 实现调用指令的选择
//     Utils::Debug::warning("调用指令选择尚未实现");
//     return false;
// }

// bool ARMInstrSelect::selectReturn(MIR::MachineInstruction* inst) {
//     // TODO: 实现返回指令的选择
//     Utils::Debug::warning("返回指令选择尚未实现");
//     return false;
// }

// MIR::MachineBasicBlock::iterator ARMInstrSelect::replaceInstruction(
//     MIR::MachineBasicBlock* block,
//     MIR::MachineBasicBlock::iterator iter,
//     const std::vector<MIR::MachineInstruction*>& armInsts) {
    
//     // 删除原指令
//     auto nextIter = block->erase(iter);
    
//     // 插入新指令
//     for (auto it = armInsts.rbegin(); it != armInsts.rend(); ++it) {
//         nextIter = block->insert(nextIter, *it);
//     }
    
//     return nextIter;
// }

// bool ARMInstrSelect::isLegalImmediate(int64_t imm, ARMInstrType type) const {
//     // TODO: 根据ARM指令类型检查立即数是否合法
//     // 不同的ARM指令对立即数有不同的约束
    
//     switch (type) {
//         case ARMInstrType::ADD:
//         case ARMInstrType::SUB:
//             // 对于ADD/SUB，立即数必须是12位以内
//             return (imm >= 0 && imm < (1 << 12));
        
//         case ARMInstrType::AND:
//         case ARMInstrType::ORR:
//         case ARMInstrType::EOR:
//             // 对于逻辑运算，立即数必须是特定模式
//             // 简化检查，实际上ARM有更复杂的规则
//             return (imm >= 0 && imm < 256);
            
//         default:
//             // 默认情况，假设不支持立即数
//             return false;
//     }
// }

// MIR::MachineBasicBlock::iterator ARMInstrSelect::loadImmediate(
//     MIR::MachineBasicBlock* block,
//     MIR::MachineBasicBlock::iterator iter,
//     int64_t imm,
//     int destReg) {
    
//     // TODO: 实现加载立即数的指令序列
//     // 对于不能直接作为指令操作数的立即数，需要先加载到寄存器
    
//     Utils::Debug::warning("加载立即数序列尚未实现");
//     return iter;
// }

// } // namespace ARM
// } // namespace Target