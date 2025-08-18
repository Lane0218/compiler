#pragma once
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/IRPassInfo.h"
#include <vector>
#include <ostream>
#include <map>

using namespace sysy;

namespace IRpass
{

// 基本块移动请求结构
struct BasicBlockMoveRequest {
    sysy::Function* sourceFunc;                    // 源函数
    sysy::Function* targetFunc;                    // 目标函数
    std::vector<sysy::BasicBlock*> blocksToMove;   // 要移动的基本块列表（按顺序）
    sysy::BasicBlock* insertAfter = nullptr;       // 在目标函数中的插入位置（nullptr表示插入到末尾）
    bool preserveOrder = true;                     // 是否保持基本块的相对顺序
};

// 基本块移动结果
struct BasicBlockMoveResult {
    bool success = false;                          // 移动是否成功
    std::map<sysy::BasicBlock*, sysy::BasicBlock*> blockMap;  // 原基本块 -> 新基本块的映射
    std::map<sysy::Value*, sysy::Value*> valueMap;            // 原值 -> 新值的映射
    std::string errorMessage;                      // 错误信息（如果失败）
};

// 通用IR指令删除工具函数
void removeInstruction(sysy::Instruction* inst);
void printCFG(sysy::Function* func, std::ostream& os);
// 新增：统一重命名SSA变量和基本块
void renameSSA(sysy::Function* func);
// 新增：批量安全删除指令
void removeDeadInstructions(sysy::Function* func, const std::vector<sysy::Instruction*>& toRemove);
// 新增：安全删除基本块（处理CFG连接、phi节点等）
void removeBasicBlockSafe(sysy::BasicBlock* block);
// 新增：清理phi节点中来自指定前驱的incoming值
void removePhiIncomingFrom(sysy::BasicBlock* block, sysy::BasicBlock* pred);
// 克隆单条指令（无虚clone，需类型分发）
std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* inst);
// 克隆指令到指定位置
void cloneInstructionsAt(sysy::BasicBlock* src, sysy::BasicBlock* dst,
                         std::list<std::unique_ptr<sysy::Instruction>>::iterator insertPos,
                         std::map<sysy::Value*, sysy::Value*>& valueMap);

// ========== 基本块移动相关函数 ==========

// 主要接口：移动多个基本块到另一个函数
BasicBlockMoveResult moveBasicBlocks(const BasicBlockMoveRequest& request);

// 辅助函数：分析基本块移动的可行性
bool canMoveBasicBlocks(const BasicBlockMoveRequest& request, std::string& errorMsg);

// 辅助函数：克隆基本块到目标函数
std::vector<sysy::BasicBlock*> cloneBasicBlocksToFunction(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    sysy::Function* targetFunc,
    sysy::BasicBlock* insertAfter,
    std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    std::map<sysy::Value*, sysy::Value*>& valueMap);

// 辅助函数：克隆终止指令和修复PHI节点
void cloneTerminatorsAndFixPhiNodes(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    std::map<sysy::Value*, sysy::Value*>& valueMap);

// 辅助函数：更新控制流连接
void updateControlFlowConnections(
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    const std::map<sysy::Value*, sysy::Value*>& valueMap);

// 辅助函数：处理PHI节点更新
void updatePhiNodesAfterMove(
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    const std::map<sysy::Value*, sysy::Value*>& valueMap);

// 辅助函数：从源函数中移除已移动的基本块
void removeMovedBlocksFromSource(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    sysy::Function* sourceFunc);

// 辅助函数：验证基本块移动后的IR正确性
bool validateIRAfterMove(sysy::Function* sourceFunc, sysy::Function* targetFunc,
                        const BasicBlockMoveResult& result);

// 辅助函数：打印基本块移动的详细信息
void printMoveDetails(const BasicBlockMoveRequest& request,
                     const BasicBlockMoveResult& result);

// ========== 重构版本的基本块移动辅助函数声明 ==========

// 阶段1: 创建所有基本块的映射
bool createAllBlockMappings(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result);

// 阶段2: 创建所有指令的空壳映射（不设置操作数）
bool createAllInstructionShells(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result);

// 阶段3: 设置所有指令的操作数（此时所有映射都已建立）
bool setAllInstructionOperands(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result);

// 阶段4: 处理PHI节点的incoming关系
bool fixAllPhiIncomingRelations(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result);

// 阶段5: 处理终止指令的目标块引用
bool fixAllTerminatorTargets(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result);

// 辅助函数：创建指令空壳（不设置操作数）
sysy::Instruction* createInstructionShell(sysy::Instruction* sourceInst, sysy::IRBuilder& builder);

// 辅助函数：设置单个指令的操作数
bool setInstructionOperands(sysy::Instruction* sourceInst, sysy::Instruction* newInst,
                           const std::map<sysy::Value*, sysy::Value*>& valueMap);

}
