# ARM寄存器分配优化方案：利用函数参数传递寄存器

## 问题分析

当前ARM后端的寄存器分配器没有将函数参数传递寄存器（X0-X7, V0-V7）包含在可分配寄存器池中，导致这些寄存器在参数使用完毕后无法被其他变量重用，造成寄存器资源浪费。

从MIR文件可以看到，函数参数已经正确处理：
```mir
move mir20104, x0 ; Initialize parameter a0 from w0
move mir20105, x1 ; Initialize parameter a1 from w1
move mir20106, x2 ; Initialize parameter a2 from w2
move mir20107, x3 ; Initialize parameter a3 from w3
```

**核心问题**：如果简单地将X0-X7加入可分配池，参数虚拟寄存器（如mir20104）可能被分配到错误的物理寄存器（如X5），导致`move mir20104, x0`变成`move x5, x0`，这是完全错误的。

**解决方案**：必须使用预着色机制，确保参数虚拟寄存器被预着色到正确的传参物理寄存器。

## 精确映射表方案

经过深入分析，采用**精确映射表方案**而非启发式搜索，确保参数到虚拟寄存器映射的准确性和可靠性：

1. **在MIR生成阶段建立精确映射**：在`MIRBuilder`中为每个函数建立参数索引到虚拟寄存器的有序映射表
2. **利用现有类型系统**：使用`RegisterManager::registerTypes`获取虚拟寄存器类型信息
3. **精确预着色**：基于映射表在寄存器分配阶段进行精确预着色，避免启发式搜索的不可靠性

## 完整修改方案

### 1. 修改 `include/mir/MIR.h` - 添加参数虚拟寄存器映射表

```cpp
class MachineFunction
{
private:
    // ... 现有成员变量 ...

    // 函数属性
    std::vector<VRegType> parameterTypes;
    VRegType              returnType;
    bool                  isExternal;

public:
    std::unordered_map<void*,int> irArgs;
    std::unordered_map<void*,int> stackParamIndex; // 栈参数索引映射

    // *** 新增：有序的参数虚拟寄存器映射表 ***
    std::vector<int> parameterVRegs;  // 按参数顺序存储对应的虚拟寄存器ID

    // *** 新增：参数虚拟寄存器管理函数 ***
    void addParameterVReg(int vreg) {
        parameterVRegs.push_back(vreg);
    }

    const std::vector<int>& getParameterVRegs() const {
        return parameterVRegs;
    }

    // ... 现有成员函数 ...
};
```

### 2. 修改 `src/mir/MIRBuilder.cpp` - 建立精确的参数映射

```cpp
// 在 buildFunction 中的参数处理部分（第二遍循环）
index = 0;
intRegCount = 0;
floatRegCount = 0;
for(auto arg=irArgList.begin();arg!=irArgList.end();++arg,++index)
{
    VRegType type = TypeConverter::convertIRTypeToVRegType((*arg)->getType());
    bool isFloatParam = (type == VRegType::FLOAT);

    if (useRegisterList[index]) {
        int vreg = getOrCreateVirtualRegister(arg->get());

        // *** 新增：只记录寄存器参数的虚拟寄存器映射 ***
        machineFunc->addParameterVReg(vreg);

        if (isFloatParam) {
            floatRegCount++;
        } else {
            intRegCount++;
        }
    } else {
        // 栈参数不记录到映射表中，直接处理
        ensureStackParameterLoaded(arg->get());
    }
}
```

### 3. 修改 `src/utils/Register.cpp` - 将传参寄存器加入可分配池

```cpp
std::vector<int> RegisterManager::getAvailableGPRs() {
    std::vector<int> regs;

    // *** 新增：添加传参寄存器 X0-X7 (caller-saved) ***
    for (int i = 0; i <= 7; i++) {
        regs.push_back(getPhysicalRegister(i, false));
    }

    // 临时寄存器 (X9-X15) - 调用者保存，适合短期使用
    for (int i = 9; i <= 15; i++) {
        regs.push_back(getPhysicalRegister(i, false));
    }

    // 被调用者保存寄存器 (X22-X28) - 适合局部变量，跨函数调用保持
    for (int i = 22; i <= 28; i++) {
        regs.push_back(getPhysicalRegister(i, false));
    }

    return regs;
}

std::vector<int> RegisterManager::getAvailableFPRs() {
    std::vector<int> regs;

    // *** 新增：添加浮点传参寄存器 V0-V7 (caller-saved) ***
    for (int i = 0; i <= 7; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }

    // 临时浮点寄存器 (V19-V31) - 调用者保存，适合短期使用
    for (int i = 19; i <= 21; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }
    for (int i = 29; i <= 31; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }

    // 被调用者保存浮点寄存器 (V8-V15) - 适合局部变量，跨函数调用保持
    for (int i = 8; i <= 15; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }

    return regs;
}
```

### 4. 修改 `include/target/arm/ARM.h` - 在ARMFunction中添加MIR函数引用

```cpp
class ARMFunction {
private:
    // ... 现有成员变量 ...
    
    // *** 新增：MIR函数引用，用于获取参数信息 ***
    const MIR::MachineFunction* mirFunction = nullptr;

public:
    // ... 现有成员函数 ...
    
    // *** 新增：设置和获取MIR函数引用 ***
    void setMIRFunction(const MIR::MachineFunction* mirFunc) {
        mirFunction = mirFunc;
    }
    
    const MIR::MachineFunction* getMIRFunction() const {
        return mirFunction;
    }
};
```

### 5. 修改 `src/target/arm/ARMInstrSelect.cpp` - 传递参数信息

```cpp
std::unique_ptr<ARMFunction> ARMInstrSelect::selectFunction(const MIR::MachineFunction *mirFunc, ARMModule *module)
{
    // 创建ARM函数
    auto armFunc = std::make_unique<ARMFunction>(mirFunc->getName());
    armFunc->setParent(module);
    armFunc->setExternal(mirFunc->getExternal());
    armFunc->setStackFrameSize(mirFunc->getStackFrameSize());
    armFunc->argsNum = mirFunc->irArgs.size();
    
    // *** 新增：保存MIR函数引用供寄存器分配器使用 ***
    armFunc->setMIRFunction(mirFunc);
    
    // 将函数添加到映射表
    functionMap[mirFunc] = armFunc.get();

    // 如果是外部函数，不需要进一步处理
    if (mirFunc->getExternal())
    {
        return armFunc;
    }

    // ... 现有代码保持不变 ...
}
```

### 6. 修改 `include/target/arm/passes/ARMRegisterAllocator.h` - 添加预着色相关声明

```cpp
class ARMRegisterAllocator {
private:
    // ... 现有成员变量 ...

    // *** 新增：预着色相关成员变量 ***
    std::set<int> precoloredVRegs;                              // 预着色的虚拟寄存器集合
    std::unordered_map<int, int> argumentVRegMapping;           // 参数虚拟寄存器到物理寄存器的映射
    std::unordered_map<int, std::set<int>> physicalRegConflicts; // 虚拟寄存器与物理寄存器的冲突关系

    // *** 新增：预着色相关函数声明 ***

    /**
     * @brief 预着色函数参数
     *
     * 基于MIR函数的参数信息，将参数虚拟寄存器预着色到对应的传参物理寄存器
     *
     * @param func ARM函数
     */
    void precolorFunctionArguments(ARMFunction* func);

    /**
     * @brief 添加虚拟寄存器与物理寄存器的冲突
     *
     * @param vreg 虚拟寄存器ID
     * @param physReg 物理寄存器ID
     */
    void addPhysicalRegisterConflict(int vreg, int physReg);

    /**
     * @brief 获取物理寄存器在可分配寄存器列表中的颜色索引
     *
     * @param physReg 物理寄存器ID
     * @param isFloatReg 是否为浮点寄存器
     * @return 颜色索引，如果不在列表中返回-1
     */
    int getColorIndexForPhysicalRegister(int physReg, bool isFloatReg) const;

    // ... 现有函数声明 ...
};
```

### 7. 修改 `src/target/arm/passes/ARMRegisterAllocator.cpp` - 实现精确预着色机制

```cpp
// 在 performRegisterAllocation 函数开始处添加预着色调用
bool ARMRegisterAllocator::performRegisterAllocation(ARMFunction* func,
                                                    const Analysis::ARMLivenessInfo& livenessInfo,
                                                    const Analysis::ARMControlFlowInfo& cfInfo)
{
    // 1. 收集虚拟寄存器并建立类型映射
    std::set<int> intVRegs, fpVRegs;

    if (isFirstAllocation) {
        collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);
        cachedIntVRegs = intVRegs;
        cachedFpVRegs = fpVRegs;
        isFirstAllocation = false;
    } else {
        intVRegs = cachedIntVRegs;
        fpVRegs = cachedFpVRegs;
    }

    // *** 新增：2. 预着色函数参数（在收集虚拟寄存器之后） ***
    precolorFunctionArguments(func);

    // *** 新增：3. 从待分配集合中排除预着色的寄存器 ***
    for (int precoloredVReg : precoloredVRegs) {
        intVRegs.erase(precoloredVReg);
        fpVRegs.erase(precoloredVReg);
    }

    // 4. 构建干涉图（分别为整数和浮点寄存器）
    buildInterferenceGraph(func, livenessInfo, cfInfo);

    // 5. 分别进行图着色
    bool intSuccess = performGraphColoring(intVRegs, false);
    bool fpSuccess = performGraphColoring(fpVRegs, true);

    return intSuccess && fpSuccess;
}

// *** 新增：实现精确预着色函数 ***
void ARMRegisterAllocator::precolorFunctionArguments(ARMFunction* func) {
    precoloredVRegs.clear();
    argumentVRegMapping.clear();

    // 获取MIR函数信息
    const MIR::MachineFunction* mirFunc = func->getMIRFunction();
    if (!mirFunc) {
        return;  // 没有MIR函数信息，跳过预着色
    }

    // 获取精确的参数信息
    const auto& parameterVRegs = mirFunc->getParameterVRegs();     // 有序的寄存器参数虚拟寄存器列表
    const auto& parameterTypes = mirFunc->parameterTypes;          // 有序的参数类型列表

    // 按参数顺序进行精确预着色
    int intArgIndex = 0;
    int floatArgIndex = 0;
    size_t paramVRegIndex = 0;  // parameterVRegs的索引

    for (size_t i = 0; i < parameterTypes.size(); i++) {
        RegisterType paramType = parameterTypes[i];

        // 判断当前参数是否使用寄存器传递
        bool useRegister = false;
        if (paramType == RegisterType::FLOAT) {
            useRegister = (floatArgIndex < 8);
        } else {
            useRegister = (intArgIndex < 8);
        }

        if (useRegister) {
            // 寄存器参数：从parameterVRegs中获取对应的虚拟寄存器
            if (paramVRegIndex < parameterVRegs.size()) {
                int vreg = parameterVRegs[paramVRegIndex];
                paramVRegIndex++;

                // 根据参数类型进行预着色
                if (paramType == RegisterType::FLOAT) {
                    int physReg = RegisterManager::getPhysicalRegister(floatArgIndex, true);
                    fpColorMapping[vreg] = physReg;
                    precoloredVRegs.insert(vreg);
                    argumentVRegMapping[vreg] = physReg;
                    floatArgIndex++;
                } else {
                    int physReg = RegisterManager::getPhysicalRegister(intArgIndex, false);
                    colorMapping[vreg] = physReg;
                    precoloredVRegs.insert(vreg);
                    argumentVRegMapping[vreg] = physReg;
                    intArgIndex++;
                }
            }
        }
        // 栈参数：不处理，直接跳过
    }
}

// *** 新增：添加物理寄存器冲突 ***
void ARMRegisterAllocator::addPhysicalRegisterConflict(int vreg, int physReg) {
    if (physicalRegConflicts.find(vreg) == physicalRegConflicts.end()) {
        physicalRegConflicts[vreg] = std::set<int>();
    }
    physicalRegConflicts[vreg].insert(physReg);
}

// *** 新增：获取物理寄存器的颜色索引 ***
int ARMRegisterAllocator::getColorIndexForPhysicalRegister(int physReg, bool isFloatReg) const {
    const auto& availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

    for (int i = 0; i < static_cast<int>(availableRegs.size()); ++i) {
        if (availableRegs[i] == physReg) {
            return i;
        }
    }
    return -1;  // 物理寄存器不在可分配列表中
}
```

### 8. 修改 `src/target/arm/passes/ARMRegisterAllocator.cpp` - 扩展干涉图构建

```cpp
// 修改 addInterference 函数，支持物理寄存器冲突
void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    if (vreg1 == vreg2) {
        return;
    }

    // 跳过已溢出的寄存器
    if (currentFunc->spilledRegs.count(vreg1) > 0 || currentFunc->spilledRegs.count(vreg2) > 0) {
        return;
    }

    // *** 新增：处理虚拟寄存器与物理寄存器的冲突 ***
    bool vreg1IsPhys = RegisterManager::isPhysicalRegister(vreg1);
    bool vreg2IsPhys = RegisterManager::isPhysicalRegister(vreg2);

    if (vreg1IsPhys && !vreg2IsPhys) {
        // vreg1是物理寄存器，vreg2是虚拟寄存器
        addPhysicalRegisterConflict(vreg2, vreg1);
        return;
    }

    if (!vreg1IsPhys && vreg2IsPhys) {
        // vreg1是虚拟寄存器，vreg2是物理寄存器
        addPhysicalRegisterConflict(vreg1, vreg2);
        return;
    }

    if (vreg1IsPhys && vreg2IsPhys) {
        // 两个都是物理寄存器，不需要处理
        return;
    }

    // 原有的虚拟寄存器间冲突处理逻辑
    RegisterType type1 = RegisterManager::getRegisterType(vreg1);
    RegisterType type2 = RegisterManager::getRegisterType(vreg2);

    if (type1 == RegisterType::FLOAT && type2 == RegisterType::FLOAT) {
        // 浮点寄存器间的干涉
        fpInterferenceGraph[vreg1].insert(vreg2);
        fpInterferenceGraph[vreg2].insert(vreg1);
    } else if (type1 != RegisterType::FLOAT && type2 != RegisterType::FLOAT) {
        // 整数寄存器间的干涉
        interferenceGraph[vreg1].insert(vreg2);
        interferenceGraph[vreg2].insert(vreg1);
    }
    // 不同类型的寄存器不会产生干涉
}
```

### 9. 修改 `src/target/arm/passes/ARMRegisterAllocator.cpp` - 修改颜色分配

```cpp
// 修改 assignColor 函数，考虑物理寄存器冲突
int ARMRegisterAllocator::assignColor(int vreg, bool isFloatReg) {
    std::set<int> usedColors = getUsedColorIndices(vreg, isFloatReg);

    // *** 新增：添加与物理寄存器冲突的颜色 ***
    if (physicalRegConflicts.find(vreg) != physicalRegConflicts.end()) {
        for (int physReg : physicalRegConflicts[vreg]) {
            int colorIndex = getColorIndexForPhysicalRegister(physReg, isFloatReg);
            if (colorIndex != -1) {
                usedColors.insert(colorIndex);
            }
        }
    }

    const auto& availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

    // 寻找第一个可用的颜色
    for (int i = 0; i < static_cast<int>(availableRegs.size()); ++i) {
        if (usedColors.find(i) == usedColors.end()) {
            // 找到可用颜色，分配给虚拟寄存器
            if (isFloatReg) {
                fpColorMapping[vreg] = availableRegs[i];
            } else {
                colorMapping[vreg] = availableRegs[i];
            }
            return availableRegs[i];
        }
    }

    // 没有找到可用颜色，需要溢出
    return -1;
}
```

### 10. 修改 `src/target/arm/passes/analysis/ARMLivenessAnalysis.cpp` - 处理BL指令

```cpp
// 在 computeDefUse 函数中修改 BL 指令的处理
case ARMInstrType::BL: {
    // 处理显式操作数
    for (const auto& operand : operands) {
        if (RegisterManager::isAllocatedRegister(operand.getValue()) && operand.isRegister()) {
            uses.insert(operand.getValue());
        }
    }

    // *** 新增：添加所有caller-saved物理寄存器作为隐式定义 ***
    // 这些寄存器在函数调用后被认为是"被破坏的"

    // 获取所有caller-saved寄存器并添加到defs中
    auto callerSavedIntRegs = RegisterManager::getCallerSavedRegisters(false);
    for (int physReg : callerSavedIntRegs) {
        defs.insert(physReg);
    }

    auto callerSavedFpRegs = RegisterManager::getCallerSavedRegisters(true);
    for (int physReg : callerSavedFpRegs) {
        defs.insert(physReg);
    }

    break;
}
```

## 关键点总结

1. **精确映射表机制**：在MIR生成阶段建立参数索引到虚拟寄存器的精确有序映射，避免启发式搜索的不可靠性
2. **只记录寄存器参数**：栈参数不参与寄存器分配，无需记录到映射表中
3. **预着色机制是必须的**：确保参数虚拟寄存器（如mir20104）被分配到正确的物理寄存器（如X0）
4. **正确的处理顺序**：先收集虚拟寄存器，再预着色，最后排除预着色寄存器
5. **物理寄存器冲突处理**：确保跨函数调用的变量不会使用被破坏的传参寄存器
6. **利用现有接口**：最大化利用现有的`RegisterManager`接口，避免重复造轮子

## 预期效果

修改后：
- 传参寄存器X0-X7, V0-V7会被包含在可分配池中
- 参数虚拟寄存器在生命周期结束后，对应的物理寄存器可以被其他变量重用
- 函数调用时，活跃性分析会正确标记这些寄存器被破坏，避免冲突
- 寄存器利用率提升，减少溢出到内存的情况

## 实施步骤

1. **第一步**：在`MIR.h`中添加参数虚拟寄存器映射表
2. **第二步**：修改`MIRBuilder.cpp`，建立精确的参数映射关系
3. **第三步**：修改`Register.cpp`中的`getAvailableGPRs()`和`getAvailableFPRs()`
4. **第四步**：在`ARM.h`中添加MIR函数引用
5. **第五步**：修改`ARMInstrSelect.cpp`，传递参数信息
6. **第六步**：在`ARMRegisterAllocator.h`中添加预着色相关声明
7. **第七步**：实现精确预着色机制和相关函数
8. **第八步**：修改干涉图构建和颜色分配
9. **第九步**：修改活跃性分析中的BL指令处理
10. **第十步**：编译测试，验证效果

## 方案优势

### 相比启发式搜索方案的优势

1. **精确性**：直接基于MIR生成时的精确映射，不依赖指令模式匹配
2. **可靠性**：参数顺序和类型都有明确的对应关系，避免了启发式搜索的不确定性
3. **简洁性**：不需要复杂的指令模式匹配逻辑，只记录必要的寄存器参数
4. **高效性**：利用现有的`registerTypes`，无需额外的类型验证
5. **扩展性**：自然处理栈参数（不记录），专注于寄存器参数的优化
6. **维护性**：映射关系清晰，便于调试和维护
## 需要修改的文件清单

1. `include/mir/MIR.h` - 添加参数虚拟寄存器映射表
2. `src/mir/MIRBuilder.cpp` - 建立精确的参数映射关系
3. `src/utils/Register.cpp` - 将传参寄存器加入可分配池
4. `include/target/arm/ARM.h` - 添加MIR函数引用
5. `src/target/arm/ARMInstrSelect.cpp` - 传递MIR函数引用
6. `include/target/arm/passes/ARMRegisterAllocator.h` - 添加预着色相关声明
7. `src/target/arm/passes/ARMRegisterAllocator.cpp` - 实现精确预着色机制
8. `src/target/arm/passes/analysis/ARMLivenessAnalysis.cpp` - 处理BL指令的caller-saved寄存器

## 测试验证

修改完成后，使用以下测试用例验证效果：

1. **基本参数传递测试**：验证参数寄存器预着色是否正确
2. **寄存器重用测试**：验证参数寄存器在参数生命周期结束后是否能被重用
3. **函数调用测试**：验证跨函数调用的寄存器冲突处理是否正确
4. **混合参数类型测试**：验证整数和浮点参数的混合处理
5. **栈参数测试**：验证超过8个参数时，只有前8个寄存器参数被预着色，栈参数正常处理

## 关键设计决策说明

1. **为什么不记录栈参数**：栈参数不会分配到寄存器，记录它们只会增加复杂性而无实际意义
2. **为什么不需要类型验证**：`RegisterManager::registerTypes`在MIR生成阶段已建立，直接使用即可
3. **为什么先收集再预着色**：`collectVirtualRegistersWithTypes`读取已有的`registerTypes`进行分类，预着色也需要读取`registerTypes`，顺序正确
4. **映射表的精确性**：`parameterVRegs`只包含寄存器参数，与`parameterTypes`中的寄存器参数一一对应

通过这些测试和设计决策确保优化方案的正确性和有效性。
