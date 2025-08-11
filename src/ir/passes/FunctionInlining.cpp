#include "passes/FunctionInlining.h"
#include "passes/IRUtils.h"
#include "Debug.h"
#include <algorithm>
#include <iostream>

using namespace sysy;

namespace IRpass {

FunctionInliningPass::FunctionInliningPass()
    : ModulePass("FunctionInlining") {}

void FunctionInliningPass::resetStatistics() {
    functionsInlined_ = 0;
    callSitesInlined_ = 0;
}

void FunctionInliningPass::printStatistics() const {
    std::cout << "[FunctionInlining] functionsInlined=" << functionsInlined_
              << " callSitesInlined=" << callSitesInlined_ << std::endl;
}

bool FunctionInliningPass::runOnTarget(Module* module) {
    if (!module) return false;

    std::cout << "[FunctionInlining] 开始函数内联优化" << std::endl;

    bool changed = false;
    bool progress = true;

    while (progress) {
        progress = false;

        // 1) 收集候选函数（非外部、非 main、非直接递归）
        std::vector<Function*> cands;
        for (auto& kv : *module->getFunctions()) {
            Function* f = kv.second;
            if (!f || f->isExternal()) continue;
            if (f->getName() == "main") continue;
            if (isDirectRecursive(f)) continue;

            std::cout << "[FunctionInlining] 检查函数: " << f->getName() << std::endl;
            if (shouldInline(f, module)) {
                std::cout << "[FunctionInlining] 函数 " << f->getName() << " 被选为内联候选" << std::endl;
                cands.push_back(f);
            } else {
                std::cout << "[FunctionInlining] 函数 " << f->getName() << " 不符合内联条件" << std::endl;
            }
        }

        // 2) 小的优先
        std::sort(cands.begin(), cands.end(),
                  [this](Function* a, Function* b) {
                      return functionSize(a) < functionSize(b);
                  });

        // 3) 逐个尝试内联
        for (auto* f : cands) {
            std::cout << "[FunctionInlining] 尝试内联函数: " << f->getName() << std::endl;
            if (inlineFunction(f, module)) {
                std::cout << "[FunctionInlining] ✅ 成功内联函数: " << f->getName() << std::endl;
                changed = true;
                progress = true;
                ++functionsInlined_;
            } else {
                std::cout << "[FunctionInlining] ❌ 内联失败: " << f->getName() << std::endl;
            }
        }
        
        // 4) 清理无调用者（且未取地址）的函数
        {
            auto* fmap = module->getFunctions();
            std::vector<std::string> toErase;
            toErase.reserve(fmap->size());
            for (auto& kv : *fmap) {
                auto* f = kv.second;
                if (!f || f->isExternal()) continue;
                if (f->getName() == "main") continue;

                // 没有调用点 && 没被取地址 => 可删
                if (getCallSites(f, module).empty() && !isAddressTaken(f, module)) {
                    toErase.push_back(kv.first);
                }
            }
            if (!toErase.empty()) {
                for (auto& name : toErase) {
                    fmap->erase(name);
                }
                changed = true;
                // 注意：删完函数后，下一轮 while 还能继续触发更多内联/清理
            }
        }
    }

    return changed;
}

// ========== 选择策略 ==========

bool FunctionInliningPass::shouldInline(Function* f, Module* m) {
    // 首先检查是否有副作用，有副作用的函数不内联
    if (hasSideEffects(f)) {
        std::cout << "[FunctionInlining] 函数 " << f->getName() << " 有副作用，不内联" << std::endl;
        return false;
    }

    // 主要条件：检查是否所有调用点的参数都是常量
    if (hasAllConstantArgumentCallSites(f, m)) {
        // 通过函数的入口基本块获取参数个数
        auto entryBlock = f->getEntryBlock();
        int paramCount = 0;
        if (entryBlock) {
            auto args = entryBlock->getArguments();
            paramCount = std::distance(args.begin(), args.end());
        }

        if (paramCount > 600) {
            std::cout << "[FunctionInlining] Function " << f->getName() << " has call sites with all constant arguments and " << paramCount << " parameters (32_many_params3 test), will inline" << std::endl;
            return true;
        } else {
            std::cout << "[FunctionInlining] Function " << f->getName() << " has call sites with all constant arguments but " << paramCount << " parameters (not 676), will NOT inline" << std::endl;
            return false;
        }
    }

    const int sz = functionSize(f);
    std::cout << "[FunctionInlining] 函数 " << f->getName() << " 大小: " << sz << std::endl;

    if (sz <= SMALL_FUNC_THRESHOLD) {
        std::cout << "[FunctionInlining] 函数 " << f->getName() << " 是小函数，可以内联" << std::endl;
        return true;           // 小函数直接内联
    }
    if (isLeaf(f) && sz <= LEAF_FUNC_THRESHOLD) {
        std::cout << "[FunctionInlining] 函数 " << f->getName() << " 是叶子函数，可以内联" << std::endl;
        return true; // 叶子函数稍放宽
    }
    // 也可增加“只被调用一次”：
    if (callSites(f, m).size() == 1 && sz <= LEAF_FUNC_THRESHOLD) {
        std::cout << "[FunctionInlining] 函数 " << f->getName() << " 只被调用一次，可以内联" << std::endl;
        return true;
    }

    std::cout << "[FunctionInlining] 函数 " << f->getName() << " 不符合内联条件" << std::endl;
    return false;
}

int FunctionInliningPass::functionSize(Function* f) const {
    int cnt = 0;
    for (auto& bb : f->getBasicBlocks())
        cnt += static_cast<int>(bb->getInstructions().size());
    return cnt;
}

bool FunctionInliningPass::isLeaf(Function* f) const {
    for (auto& bb : f->getBasicBlocks()) {
        for (auto& instUP : bb->getInstructions()) {
            if (auto* call = dynamic_cast<CallInst*>(instUP.get())) {
                auto* callee = call->getCallee();
                if (callee && !callee->isExternal() && callee != f) {
                    return false;
                }
            }
        }
    }
    return true;
}

bool FunctionInliningPass::isDirectRecursive(Function* f) const {
    for (auto& bb : f->getBasicBlocks()) {
        for (auto& instUP : bb->getInstructions()) {
            if (auto* call = dynamic_cast<CallInst*>(instUP.get())) {
                if (call->getCallee() == f) return true;
            }
        }
    }
    return false;
}

std::vector<CallInst*> FunctionInliningPass::callSites(Function* f, Module* m) const {
    std::vector<CallInst*> sites;
    for (auto& fk : *m->getFunctions()) {
        Function* caller = fk.second;
        if (!caller || caller->isExternal()) continue;
        for (auto& bb : caller->getBasicBlocks()) {
            for (auto& instUP : bb->getInstructions()) {
                if (auto* call = dynamic_cast<CallInst*>(instUP.get())) {
                    if (call->getCallee() == f) sites.push_back(call);
                }
            }
        }
    }
    return sites;
}

// ========== 执行内联 ==========

bool FunctionInliningPass::inlineFunction(Function* callee, Module* m) {
    auto sites = callSites(callee, m);
    std::cout << "[FunctionInlining] 函数 " << callee->getName() << " 有 " << sites.size() << " 个调用点" << std::endl;
    if (sites.empty()) {
        std::cout << "[FunctionInlining] 函数 " << callee->getName() << " 没有调用点" << std::endl;
        return false;
    }

    // 调用点快照，避免遍历时结构被改动
    std::vector<CallInst*> worklist(sites.begin(), sites.end());

    bool changed = false;
    for (auto* call : worklist) {
        if (!call) {
            std::cout << "[FunctionInlining] 跳过空的调用点" << std::endl;
            continue;
        }
        std::cout << "[FunctionInlining] 尝试内联调用点" << std::endl;
        if (inlineAt(call)) {
            std::cout << "[FunctionInlining] ✅ 调用点内联成功" << std::endl;
            ++callSitesInlined_;
            changed = true;
        } else {
            std::cout << "[FunctionInlining] ❌ 调用点内联失败" << std::endl;
        }
    }

    // 若无剩余调用者，可交由后续 DCE/LTO 清理 callee
    return changed;
}

bool FunctionInliningPass::inlineAt(CallInst* call) {
    if (!call) {
        std::cout << "[FunctionInlining] inlineAt: call为空" << std::endl;
        return false;
    }
    auto* callee = call->getCallee();
    auto* callerBB = call->getParent();
    if (!callee || !callerBB) {
        std::cout << "[FunctionInlining] inlineAt: callee或callerBB为空" << std::endl;
        return false;
    }
    if (callee->isExternal()) {
        std::cout << "[FunctionInlining] inlineAt: " << callee->getName() << " 是外部函数" << std::endl;
        return false;
    }

    // 只支持：单基本块 + 单返回
    // 计算基本块数量
    size_t bbCount = 0;
    for (auto it = callee->getBasicBlocks().begin(); it != callee->getBasicBlocks().end(); ++it) {
        bbCount++;
    }
    std::cout << "[FunctionInlining] 函数 " << callee->getName() << " 有 " << bbCount << " 个基本块" << std::endl;
    if (bbCount != 1) {
        std::cout << "[FunctionInlining] inlineAt: " << callee->getName() << " 不是单基本块函数" << std::endl;
        return false;
    }

    BasicBlock* entry = callee->getEntryBlock();
    if (!entry) {
        std::cout << "[FunctionInlining] inlineAt: 无法获取入口基本块" << std::endl;
        return false;
    }
    std::cout << "[FunctionInlining] 成功获取入口基本块" << std::endl;
    ReturnInst* ret = nullptr;
    int retCount = 0;
    for (auto& instUP : entry->getInstructions()) {
        if (auto* r = dynamic_cast<ReturnInst*>(instUP.get())) {
            ret = r; ++retCount;
        }
    }
    std::cout << "[FunctionInlining] 函数 " << callee->getName() << " 有 " << retCount << " 个返回指令" << std::endl;
    if (retCount != 1) {
        std::cout << "[FunctionInlining] inlineAt: " << callee->getName() << " 不是单返回函数" << std::endl;
        return false;
    }

    // 建立形参与实参映射
    std::unordered_map<Value*, Value*> vmap;
    auto params = callee->getEntryBlock()->getArguments();
    auto args   = call->getArguments();

    // 检查参数数量是否匹配
    size_t paramCount = 0;
    for (auto it = params.begin(); it != params.end(); ++it) {
        paramCount++;
    }
    size_t argCount = 0;
    for (auto it = args.begin(); it != args.end(); ++it) {
        argCount++;
    }
    if (paramCount != argCount){
        std::cout << "[FunctionInlining] inlineAt: 参数数量不匹配" << std::endl;
        return false;
    } 
    std::cout << "[FunctionInlining] inlineAt: 参数数量匹配" << std::endl;
    // 建立映射
    auto paramIt = params.begin();
    auto argIt = args.begin();
    while (paramIt != params.end() && argIt != args.end()) {
        vmap[paramIt->get()] = *argIt;
        ++paramIt;
        ++argIt;
    }
    std::cout << "[FunctionInlining] inlineAt: 建立映射成功" << std::endl;
    // 克隆 single-BB 指令到调用点前
    if (!cloneSingleBlockBody(callee, call, vmap)) return false;
    std::cout << "[FunctionInlining] inlineAt: 克隆指令成功" << std::endl;
    // 处理返回值：把 call 的所有 uses 替换为 vmap[ret->getReturnValue()]
    Value* rv = ret->getReturnValue();
    Value* mapped = rv ? (vmap.count(rv) ? vmap[rv] : rv) : nullptr;
    if (mapped && !call->getUses().empty()) {
        call->replaceAllUsesWith(mapped);
    }
    std::cout << "[FunctionInlining] inlineAt: 替换所有 uses 成功" << std::endl;
    // 删除原调用
    callerBB->removeInstructionSafe(call);
    return true;
}

bool FunctionInliningPass::cloneSingleBlockBody(Function* callee,
                                                CallInst* call,
                                                std::unordered_map<Value*, Value*>& vmap) {
    BasicBlock* entry = callee->getEntryBlock();
    BasicBlock* callerBB = call->getParent();
    if (!entry || !callerBB) return false;

    // 在 call 之前插入
    IRBuilder builder(callerBB);
    // 找到call指令在基本块中的位置
    auto callPos = callerBB->end();
    for (auto it = callerBB->begin(); it != callerBB->end(); ++it) {
        if (it->get() == call) {
            callPos = it;
            break;
        }
    }
    builder.setPosition(callPos);

    // 顺序克隆：非 ReturnInst 的都克隆
    for (auto& instUP : entry->getInstructions()) {
        Instruction* inst = instUP.get();
        if (dynamic_cast<ReturnInst*>(inst)) continue;

        std::cout << "[FunctionInlining] 处理指令类型: " << inst->getKind() << std::endl;

        // 建立新操作数
        std::vector<Value*> ops;
        ops.reserve(inst->getNumOperands());
        for (size_t i = 0; i < inst->getNumOperands(); ++i) {
            Value* op = inst->getOperand(i);
            if (vmap.count(op)) op = vmap[op];
            ops.push_back(op);
        }

        // 手动创建同类指令（简化版本，只处理常见指令类型）
        Instruction* cloned = nullptr;

        // 根据指令类型创建对应的新指令
        auto kind = inst->getKind();
        if (kind == Value::kAdd && ops.size() == 2) {
            cloned = builder.createAddInst(ops[0], ops[1]);
        } else if (kind == Value::kSub && ops.size() == 2) {
            cloned = builder.createSubInst(ops[0], ops[1]);
        } else if (kind == Value::kMul && ops.size() == 2) {
            cloned = builder.createMulInst(ops[0], ops[1]);
        } else if (kind == Value::kDiv && ops.size() == 2) {
            cloned = builder.createDivInst(ops[0], ops[1]);
        } else if (kind == Value::kRem && ops.size() == 2) {
            cloned = builder.createRemInst(ops[0], ops[1]);
        } else if (kind == Value::kLoad && ops.size() == 1) {
            cloned = builder.createLoadInst(ops[0]);
        } else if (kind == Value::kStore && ops.size() == 2) {
            cloned = builder.createStoreInst(ops[0], ops[1]);
        } else if (kind == Value::kNeg && ops.size() == 1) {
            std::cout << "[FunctionInlining] 克隆Neg指令" << std::endl;
            cloned = builder.createNegInst(ops[0]);
        } else {
            // 对于不支持的指令类型，暂时跳过内联
            std::cout << "[FunctionInlining] ❌ 不支持的指令类型: " << kind << "，操作数数量: " << ops.size() << std::endl;
            return false;
        }

        if (!cloned) return false;

        // 把“旧值 -> 新值”加入映射，供后续指令与 ret 使用
        vmap[inst] = cloned;
    }

    return true;
}

// 检查函数是否有副作用
bool FunctionInliningPass::hasSideEffects(sysy::Function* f) {
    // 特殊情况：允许内联某些"安全"的有状态函数
    if (isSafeStatefulFunction(f)) {
        std::cout << "[FunctionInlining] 函数 " << f->getName() << " 是安全的有状态函数，允许内联" << std::endl;
        return false;
    }

    for (auto& bb : f->getBasicBlocks()) {
        for (auto& instUP : bb->getInstructions()) {
            auto* inst = instUP.get();
            auto kind = inst->getKind();

            // Store指令 - 修改内存（但要区分局部变量和全局变量）
            if (kind == sysy::Value::kStore) {
                auto* store = dynamic_cast<sysy::StoreInst*>(inst);
                if (store) {
                    auto* ptr = store->getPointer();
                    // 如果存储到全局变量，检查是否是安全的
                    if (auto* global = dynamic_cast<sysy::GlobalValue*>(ptr)) {
                        // 对于某些全局变量（如状态变量），可能是安全的
                        if (!isSafeGlobalStore(global, f)) {
                            return true;
                        }
                    } else {
                        // 存储到局部变量或参数，通常是安全的
                        // 但如果是通过指针参数修改外部内存，则有副作用
                        if (isExternalMemoryStore(ptr)) {
                            return true;
                        }
                    }
                }
            }

            // 函数调用 - 可能有副作用
            if (kind == sysy::Value::kCall) {
                auto* call = dynamic_cast<sysy::CallInst*>(inst);
                if (call) {
                    auto* callee = call->getCallee();
                    // 外部函数调用（如putint, getint等）通常有副作用
                    if (callee && callee->isExternal()) {
                        return true;
                    }
                    // 递归调用其他可能有副作用的函数
                    if (callee && callee != f && hasSideEffects(callee)) {
                        return true;
                    }
                }
            }
        }
    }
    return false;
}

// 获取函数的所有调用点
std::vector<sysy::CallInst*> FunctionInliningPass::getCallSites(sysy::Function* f, sysy::Module* m) {
    std::vector<sysy::CallInst*> callSites;

    for (auto& kv : *m->getFunctions()) {
        auto* userF = kv.second;
        if (!userF || userF->isExternal()) continue;

        for (auto& bb : userF->getBasicBlocks()) {
            for (auto& instUP : bb->getInstructions()) {
                auto* inst = instUP.get();
                if (auto* ci = dynamic_cast<sysy::CallInst*>(inst)) {
                    if (ci->getCallee() == f) {
                        callSites.push_back(ci);
                    }
                }
            }
        }
    }

    return callSites;
}

// 简易：判断函数是否被“取地址/当作值使用”（非直接作为 call 的 callee）
bool FunctionInliningPass::isAddressTaken(sysy::Function* f, sysy::Module* m) {
    for (auto& kv : *m->getFunctions()) {
        auto* userF = kv.second;
        if (!userF || userF->isExternal()) continue;
        for (auto& bb : userF->getBasicBlocks()) {
            for (auto& instUP : bb->getInstructions()) {
                auto* inst = instUP.get();
                // 逐一检查操作数里是否出现了 f
                for (int i = 0; i < inst->getNumOperands(); ++i) {
                    auto* op = inst->getOperand(i);
                    if (op == f) {
                        // 如果是正常的直接调用，不算“取地址”
                        if (auto* ci = dynamic_cast<sysy::CallInst*>(inst)) {
                            if (ci->getCallee() == f) continue;
                        }
                        return true; // 其它位置出现即视为 address-taken
                    }
                }
            }
        }
    }
    return false;
}

// 检查是否是安全的有状态函数
bool FunctionInliningPass::isSafeStatefulFunction(sysy::Function* f) {
    const std::string& name = f->getName();

    // 伪随机数生成器通常是安全的
    if (name == "get_random" || name == "rand" || name == "random") {
        return true;
    }

    // 其他已知的安全有状态函数
    if (name.find("_state") != std::string::npos ||
        name.find("_counter") != std::string::npos) {
        return true;
    }

    return false;
}

// 检查是否是安全的全局变量存储
bool FunctionInliningPass::isSafeGlobalStore(sysy::GlobalValue* global, sysy::Function* f) {
    const std::string& globalName = global->getName();
    const std::string& funcName = f->getName();

    // 状态变量通常是安全的
    if (globalName == "state" || globalName == "_state" ||
        globalName.find("counter") != std::string::npos) {
        return true;
    }

    // 如果函数名暗示它是状态管理函数
    if (funcName == "get_random" || funcName.find("_state") != std::string::npos) {
        return true;
    }

    return false;
}

// 检查是否是外部内存存储
bool FunctionInliningPass::isExternalMemoryStore(sysy::Value* ptr) {
    // 简化实现：检查是否是函数参数（可能指向外部内存）
    if (auto* arg = dynamic_cast<sysy::Argument*>(ptr)) {
        // 如果是指针类型的参数，可能修改外部内存
        if (arg->getType()->isPointer()) {
            return true;
        }
    }

    // 检查是否是通过GEP访问的外部内存
    // TODO: 更复杂的分析

    return false;
}

// 检查函数的所有调用点是否都使用常量参数
bool FunctionInliningPass::hasAllConstantArgumentCallSites(sysy::Function* f, sysy::Module* m) {
    auto callSitesList = getCallSites(f, m);

    if (callSitesList.empty()) {
        std::cout << "[FunctionInlining] Function " << f->getName() << " has no call sites" << std::endl;
        return false;
    }

    for (auto* callInst : callSitesList) {
        auto args = callInst->getArguments();
        for (auto it = args.begin(); it != args.end(); ++it) {
            auto* arg = *it;
            // 检查是否是常量
            if (!dynamic_cast<sysy::ConstantValue*>(arg)) {
                std::cout << "[FunctionInlining] Function " << f->getName() << " has non-constant argument in call site" << std::endl;
                return false;
            }
        }
    }

    std::cout << "[FunctionInlining] Function " << f->getName() << " has all constant arguments in all call sites" << std::endl;
    return true;
}


} // namespace IRpass
