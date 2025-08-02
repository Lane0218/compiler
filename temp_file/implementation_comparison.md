# 溢出策略对比：当前实现 vs 新策略

## 当前实现的问题

### 1. 硬编码物理寄存器占用
```cpp
// 当前代码中的硬编码
const int TEMP_REG = 17;      // X17被永久占用
const int TEMP_BASE_REG = 16; // X16被永久占用

// 问题：减少了可用于分配的寄存器数量
```

### 2. 单一临时寄存器处理所有溢出
```cpp
// 当前实现：所有溢出都使用同一个X17
LDR X17, [X29, #offset1]  // 加载vreg100
ADD vreg200, X17, vreg300
LDR X17, [X29, #offset1]  // 再次加载vreg100（重复加载！）
MUL vreg400, X17, vreg500
```

## 新策略的优势

### 1. 临时虚拟寄存器参与分配
```cpp
// 新策略：每个使用点独立的临时寄存器
LDR vreg1000, [X29, #offset1]  // 可能被分配到X5
ADD vreg200, vreg1000, vreg300
LDR vreg1001, [X29, #offset1]  // 可能被分配到X7  
MUL vreg400, vreg1001, vreg500

// vreg1000和vreg1001参与图着色，可能获得不同的物理寄存器
```

### 2. 更好的寄存器利用
```cpp
// 理想情况：如果vreg1000的生命周期短
LDR X5, [X29, #offset1]
ADD vreg200, X5, vreg300
// X5现在可以被重用于其他目的
MOV X5, vreg600  // X5被重用
LDR X7, [X29, #offset1]  
MUL vreg400, X7, vreg500
```

## 实现步骤

### 第一步：修改handleSpill方法
```cpp
void ARMRegisterAllocator::handleSpill(ARMFunction *func, int spilledVReg) {
    // 原来：直接插入LDR/STR指令使用X17
    // insertSpillInstructions(func, spilledVReg, offset);
    
    // 新策略：创建临时虚拟寄存器
    createSpillTemporaries(func, spilledVReg, offset);
}
```

### 第二步：分析并创建临时寄存器
```cpp
void ARMRegisterAllocator::createSpillTemporaries(ARMFunction *func, int spilledVReg, int stackOffset) {
    for (auto &bb : func->getBasicBlocks()) {
        for (auto &inst : bb->instructions) {
            // 分析指令中spilledVReg的使用
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                if (operand_uses_spilledVReg(inst, i, spilledVReg)) {
                    if (is_def_position(inst, i)) {
                        int storeTemp = nextTempVReg++;
                        // 记录：storeTemp用于在inst的位置i存储spilledVReg
                    } else {
                        int loadTemp = nextTempVReg++;
                        // 记录：loadTemp用于在inst的位置i加载spilledVReg
                    }
                }
            }
        }
    }
}
```

### 第三步：重写函数
```cpp
void ARMRegisterAllocator::rewriteFunctionWithSpillTemps(ARMFunction *func) {
    for (auto &bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        
        for (auto &inst : bb->instructions) {
            // 1. 插入此指令需要的LDR指令
            insertLoadInstructions(newInstructions, inst.get());
            
            // 2. 重写指令，替换溢出寄存器为临时寄存器
            auto newInst = rewriteInstructionWithTemps(inst.get());
            newInstructions.push_back(std::move(newInst));
            
            // 3. 插入此指令需要的STR指令
            insertStoreInstructions(newInstructions, inst.get());
        }
        
        bb->instructions = std::move(newInstructions);
    }
}
```

### 第四步：修改主分配循环
```cpp
bool ARMRegisterAllocator::allocateRegisters(ARMFunction *func) {
    while (attempt <= maxAttempts) {
        // 收集虚拟寄存器（包括临时虚拟寄存器）
        std::set<int> allVRegs = collectAllVirtualRegisters(func);
        allVRegs.insert(createdTempVRegs.begin(), createdTempVRegs.end());
        
        // 执行图着色
        bool success = performRegisterAllocation(func, allVRegs);
        
        if (success) {
            rewriteFunctionWithSpillTemps(func);
            return true;
        }
        
        // 处理溢出（创建更多临时寄存器）
        handleSpill(func, selectSpillCandidate());
        attempt++;
    }
}
```

## 预期效果

### 寄存器利用率提升
- 当前：X16, X17被永久占用，可用寄存器减少2个
- 新策略：所有寄存器都可参与分配，临时寄存器获得最优分配

### 内存访问优化
- 当前：可能出现重复的LDR指令
- 新策略：每个临时寄存器独立分配，可能减少内存访问

### 代码质量提升
- 当前：硬编码依赖特定物理寄存器
- 新策略：完全依赖图着色算法，更加灵活

## 实现建议

1. **渐进式实现**：先实现基本的临时虚拟寄存器创建，再优化
2. **保持兼容性**：可以通过编译选项在两种策略间切换
3. **充分测试**：确保新策略在各种情况下都能正确工作
4. **性能评估**：对比两种策略的寄存器利用率和生成代码质量

这个新策略可以显著提升寄存器分配的效果，特别是在寄存器压力较大的情况下。
