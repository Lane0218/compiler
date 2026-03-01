# ARM指令调度实现方案

## 1. 项目架构分析

### 1.1 编译流程
```
SysY源码 → IR → MIR → ARM指令选择 → ARM优化 → 寄存器分配 → 代码生成
                                    ↑
                              指令调度在此处实现
```

### 1.2 关键组件
- **MIR层**: 平台无关的机器指令表示
- **ARM指令选择**: `ARMInstrSelect` 将MIR转换为ARM指令
- **ARM优化管道**: 
  - `ARMPreRegAllocOptimizer`: 寄存器分配前优化
  - `ARMPostRegAllocOptimizer`: 寄存器分配后优化
- **Pass框架**: 基于`ARMPass`的统一优化框架

### 1.3 现有Pass架构
- **基类**: `ARMPass` → `PreRegAllocPass` / `PostRegAllocPass`
- **Pass管理**: 支持依赖关系、优先级、无效化机制
- **执行模式**: 函数级优化，每个Pass对`ARMFunction`进行操作

## 2. 指令调度实现位置

### 2.1 推荐方案：寄存器分配前调度
**位置**: `ARMPreRegAllocOptimizer`中的`ARMInstructionScheduling` Pass

**理由**:
1. **更大调度自由度**: 虚拟寄存器不受物理寄存器限制
2. **减少寄存器压力**: 通过调度降低同时活跃的虚拟寄存器数量
3. **架构一致性**: 符合现有的Pre-RA优化框架
4. **已有基础**: 代码中已预留`ARMInstructionScheduling`类声明

### 2.2 执行时机
```cpp
// ARMPreRegAllocOptimizer::initDefaultPasses()中的顺序
if (optLevel >= 2) {
    addPass(createInstructionCombining());           // 优先级20
    addPass(createPeepholeOptimization());           // 优先级25  
    addPass(createMachineCodePeephole());            // 优先级30
    addPass(createConditionalExecutionOptimization()); // 优先级35
    addPass(createVirtualRegisterCoalescing());      // 优先级40
    addPass(createInstructionScheduling());          // 优先级50 ← 最后执行
}
```

## 3. 核心数据结构设计

### 3.1 调度节点
```cpp
struct ScheduleNode {
    ARMInstruction* instruction;           // 对应的ARM指令
    std::vector<ScheduleNode*> predecessors; // 数据依赖的前驱
    std::vector<ScheduleNode*> successors;   // 数据依赖的后继
    
    // 调度属性
    int latency;                          // 指令延迟
    int earliestTime;                     // 最早可调度时间
    int priority;                         // 调度优先级
    bool scheduled;                       // 是否已调度
    
    // ARM64特定属性
    ARMResourceType resourceType;         // 使用的执行单元类型
    int throughput;                       // 吞吐量(每周期可发射数)
};
```

### 3.2 依赖关系
```cpp
enum class DependencyType {
    DATA_RAW,    // Read After Write (真依赖)
    DATA_WAR,    // Write After Read (反依赖)
    DATA_WAW,    // Write After Write (输出依赖)
    CONTROL,     // 控制依赖
    MEMORY,      // 内存依赖
    RESOURCE     // 资源依赖
};

struct Dependency {
    ScheduleNode* producer;
    ScheduleNode* consumer;
    DependencyType type;
    int latency;                         // 依赖延迟
};
```

### 3.3 ARM64资源模型
```cpp
enum class ARMResourceType {
    INTEGER_ALU,     // 整数ALU
    INTEGER_MUL,     // 整数乘法器
    INTEGER_DIV,     // 整数除法器
    FP_ALU,          // 浮点ALU
    FP_MUL,          // 浮点乘法器
    FP_DIV,          // 浮点除法器
    LOAD_STORE,      // 内存访问单元
    BRANCH           // 分支单元
};
```

## 4. 算法设计

### 4.1 List Scheduling算法
**选择理由**:
- 贪婪策略，实现相对简单
- 在编译器中广泛使用，效果稳定
- 适合基本块内的局部调度
- 可扩展性好，易于添加启发式策略

### 4.2 算法流程
```
1. 构建依赖图
   ├── 分析数据依赖 (RAW/WAR/WAW)
   ├── 分析控制依赖
   ├── 分析内存依赖
   └── 分析资源依赖

2. 计算调度优先级
   ├── 关键路径长度
   ├── 指令延迟权重
   ├── 后继指令数量
   └── 寄存器压力考虑

3. List Scheduling主循环
   ├── 维护Ready List (可调度指令队列)
   ├── 贪婪选择最高优先级指令
   ├── 更新时间和依赖关系
   └── 将新的Ready指令加入队列

4. 重构指令序列
   └── 按调度结果重新排列基本块中的指令
```

### 4.3 优先级计算策略
```cpp
int calculatePriority(ScheduleNode* node) {
    int priority = 0;
    
    // 1. 关键路径长度 (权重最高)
    priority += calculateCriticalPathLength(node) * 100;
    
    // 2. 指令延迟
    priority += node->latency * 50;
    
    // 3. 后继指令数量 (更多后继 = 更高优先级)
    priority += node->successors.size() * 20;
    
    // 4. 寄存器压力 (减少活跃寄存器数量)
    priority += calculateRegisterPressureReduction(node) * 30;
    
    // 5. 资源利用率 (平衡不同执行单元的使用)
    priority += calculateResourceBalance(node) * 10;
    
    return priority;
}
```

## 5. ARM64指令延迟模型

### 5.1 延迟表设计
基于ARM Cortex-A76/A78的典型延迟:

```cpp
class ARMSchedulingModel {
public:
    static int getLatency(ARMInstrType opcode) {
        switch (opcode) {
            // 整数算术 - 1周期
            case ARMInstrType::ADD:
            case ARMInstrType::SUB:
            case ARMInstrType::MOV:
                return 1;
                
            // 整数乘法 - 3周期
            case ARMInstrType::MUL:
                return 3;
                
            // 整数除法 - 12-20周期
            case ARMInstrType::SDIV:
                return 16;
                
            // 浮点算术
            case ARMInstrType::FADD:
            case ARMInstrType::FSUB:
                return 2;
            case ARMInstrType::FMUL:
                return 4;
            case ARMInstrType::FDIV:
                return 16;
                
            // 内存访问 (L1缓存命中)
            case ARMInstrType::LDR:
            case ARMInstrType::STR:
                return 3;
                
            // 分支指令
            case ARMInstrType::B:
            case ARMInstrType::BCOND:
                return 1;
                
            default:
                return 1;
        }
    }
    
    static ARMResourceType getResourceType(ARMInstrType opcode);
    static int getThroughput(ARMInstrType opcode);
    static bool hasResourceConflict(ARMInstrType op1, ARMInstrType op2);
};
```

### 5.2 资源冲突检测
```cpp
bool hasResourceConflict(ARMInstrType op1, ARMInstrType op2) {
    ARMResourceType res1 = getResourceType(op1);
    ARMResourceType res2 = getResourceType(op2);
    
    // 同一类型资源冲突
    if (res1 == res2) {
        return getThroughput(op1) + getThroughput(op2) > getResourceCapacity(res1);
    }
    
    // 特殊冲突情况
    if ((res1 == ARMResourceType::INTEGER_DIV || res2 == ARMResourceType::INTEGER_DIV) &&
        (res1 == ARMResourceType::FP_DIV || res2 == ARMResourceType::FP_DIV)) {
        return true; // 除法器共享
    }
    
    return false;
}
```

## 6. 依赖分析实现

### 6.1 数据依赖检测
```cpp
bool hasDataDependency(ARMInstruction* producer, ARMInstruction* consumer) {
    // 获取producer的定义寄存器
    auto producerDefs = getDefinedRegisters(producer);
    // 获取consumer的使用寄存器
    auto consumerUses = getUsedRegisters(consumer);
    auto consumerDefs = getDefinedRegisters(consumer);
    
    // RAW依赖: producer定义的寄存器被consumer使用
    for (int defReg : producerDefs) {
        if (consumerUses.count(defReg)) {
            return true; // RAW依赖
        }
    }
    
    // WAW依赖: producer和consumer定义同一寄存器
    for (int defReg : producerDefs) {
        if (consumerDefs.count(defReg)) {
            return true; // WAW依赖
        }
    }
    
    return false;
}
```

### 6.2 内存依赖分析
```cpp
bool hasMemoryDependency(ARMInstruction* inst1, ARMInstruction* inst2) {
    bool inst1IsMemory = isMemoryInstruction(inst1);
    bool inst2IsMemory = isMemoryInstruction(inst2);
    
    if (!inst1IsMemory && !inst2IsMemory) {
        return false;
    }
    
    // 保守策略: 所有内存操作之间都有依赖
    // 可以通过别名分析进行优化
    if (inst1IsMemory && inst2IsMemory) {
        return true;
    }
    
    // Store-Load依赖
    if (isStoreInstruction(inst1) && isLoadInstruction(inst2)) {
        return true;
    }
    
    return false;
}
```

### 6.3 控制依赖处理
```cpp
bool hasControlDependency(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 分支指令与后续指令的控制依赖
    if (isBranchInstruction(inst1)) {
        return true;
    }
    
    // 函数调用的控制依赖
    if (isCallInstruction(inst1)) {
        return true;
    }
    
    return false;
}
```

## 7. 与现有框架集成

### 7.1 Pass类实现
```cpp
class ARMInstructionScheduling : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override {
        if (!func || func->getExternal()) {
            return false;
        }

        bool changed = false;

        // 对每个基本块进行调度
        for (auto& bb : func->getBasicBlocks()) {
            if (shouldScheduleBlock(bb.get())) {
                if (scheduleBasicBlock(bb.get())) {
                    changed = true;
                }
            }
        }

        return changed;
    }

    std::string getName() const override {
        return "ARMInstructionScheduling";
    }

    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 50; }

    std::vector<std::string> getRequiredPasses() const override {
        return {"ARMPreRegAllocInstructionCombining"}; // 需要先完成指令合并
    }

    std::vector<std::string> getInvalidatedPasses() const override {
        return {}; // 调度不会使其他分析无效
    }
};
```

### 7.2 Pass工厂集成
```cpp
// 在ARMPreRegAllocPasses.cpp中添加
namespace PreRegAllocPassFactory {
    std::unique_ptr<PreRegAllocPass> createInstructionScheduling() {
        return std::make_unique<ARMInstructionScheduling>();
    }
}
```

### 7.3 优化器集成
```cpp
// 在ARMPreRegAllocOptimizer::initDefaultPasses()中
if (optLevel >= 2) {
    // ... 其他pass
    addPass(PreRegAllocPassFactory::createInstructionScheduling());
}
```

## 8. 实现细节考虑

### 8.1 基本块调度条件
```cpp
bool shouldScheduleBlock(ARMBasicBlock* bb) {
    // 跳过太小的基本块
    if (bb->getInstructionCount() < 3) {
        return false;
    }

    // 跳过只有分支指令的基本块
    if (hasOnlyBranchInstructions(bb)) {
        return false;
    }

    // 跳过异常处理基本块
    if (isExceptionHandlingBlock(bb)) {
        return false;
    }

    return true;
}
```

### 8.2 寄存器压力考虑
```cpp
int calculateRegisterPressureReduction(ScheduleNode* node) {
    // 计算调度该指令对寄存器压力的影响
    int reduction = 0;

    // 如果指令消费了很多寄存器，提高优先级
    reduction += getUsedRegisterCount(node->instruction) * 5;

    // 如果指令是最后使用某个寄存器，提高优先级
    for (int reg : getUsedRegisters(node->instruction)) {
        if (isLastUse(reg, node)) {
            reduction += 10;
        }
    }

    return reduction;
}
```

### 8.3 调试和验证
```cpp
class SchedulingValidator {
public:
    static bool validateSchedule(ARMBasicBlock* originalBB,
                               const std::vector<ARMInstruction*>& scheduledInsts) {
        // 验证指令数量不变
        if (originalBB->getInstructionCount() != scheduledInsts.size()) {
            return false;
        }

        // 验证所有依赖关系都被保持
        return validateDependencies(scheduledInsts);
    }

private:
    static bool validateDependencies(const std::vector<ARMInstruction*>& insts);
};
```

## 9. 性能优化策略

### 9.1 启发式优化
- **关键路径优先**: 优先调度关键路径上的指令
- **资源平衡**: 平衡不同执行单元的使用
- **寄存器压力感知**: 减少寄存器溢出
- **缓存友好**: 考虑内存访问的局部性

### 9.2 特殊情况处理
- **循环边界**: 特殊处理循环的边界条件
- **函数调用**: 保持调用约定的正确性
- **异常处理**: 不调度异常处理相关的指令

## 10. 测试和验证方案

### 10.1 正确性测试
- 使用现有测试用例验证功能正确性
- 添加调度前后的语义等价性检查
- 特别关注边界情况和复杂控制流

### 10.2 性能测试
- 使用性能测试用例评估调度效果
- 重点测试计算密集型程序
- 比较调度前后的指令级并行度

### 10.3 回归测试
- 确保调度不会破坏现有功能
- 验证与其他优化pass的兼容性
- 测试不同优化级别下的行为

## 11. 实现路线图

### 阶段1: 基础框架 (1-2周)
- [ ] 实现`ARMInstructionScheduling` Pass基础框架
- [ ] 集成到`ARMPreRegAllocOptimizer`
- [ ] 实现基本的依赖图构建
- [ ] 添加简单的List Scheduling算法

### 阶段2: 依赖分析 (1-2周)
- [ ] 完善数据依赖检测
- [ ] 实现内存依赖分析
- [ ] 添加控制依赖处理
- [ ] 实现ARM64指令延迟模型

### 阶段3: 调度优化 (2-3周)
- [ ] 实现优先级计算策略
- [ ] 添加寄存器压力考虑
- [ ] 实现资源冲突检测
- [ ] 优化调度算法性能

### 阶段4: 测试和调优 (1-2周)
- [ ] 添加全面的测试用例
- [ ] 性能评估和调优
- [ ] 调试和修复问题
- [ ] 文档完善

## 12. 风险和缓解策略

### 12.1 主要风险
- **复杂性**: 指令调度算法复杂，容易引入bug
- **性能**: 调度可能不会带来预期的性能提升
- **兼容性**: 可能与现有优化产生冲突

### 12.2 缓解策略
- **渐进式开发**: 从简单算法开始，逐步完善
- **充分测试**: 建立完整的测试体系
- **可配置性**: 提供开关控制调度的启用/禁用
- **回退机制**: 在出现问题时能够快速回退

## 13. 关键实现要点

### 13.1 与现有ARMInstruction接口兼容
- 使用现有的`ARMInstruction`和`ARMOperand`类
- 利用现有的寄存器管理机制
- 遵循现有的Pass执行模式

### 13.2 利用现有分析信息
- 复用`ARMLivenessAnalysis`的活跃性信息
- 利用`ARMControlFlowAnalysis`的控制流信息
- 与现有的寄存器分配器协调

### 13.3 保持架构一致性
- 遵循现有的Pass优先级和依赖管理
- 使用统一的调试和日志机制
- 保持与其他优化pass的兼容性

这个方案充分考虑了你现有的代码架构，确保了与现有框架的兼容性，并提供了详细的实现路径。重点是在ARM层实现指令调度，利用具体的ARM64指令特性，在寄存器分配前进行优化，以获得最大的调度自由度和优化效果。
