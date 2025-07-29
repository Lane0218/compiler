# ARM浮点寄存器修复工作总结

## 🎯 主要目标
解决ARM编译器中**浮点寄存器命名问题** - 生成的汇编代码中浮点寄存器编号错误（如s41, s42, s43而不是s0-s31范围内的正确编号）。

## 🔍 问题分析过程

### 1. 初始问题发现
- testdata/functional/96_matrix_add.sy编译失败
- 汇编器报错：`Error: operand 1 must be a floating-point register -- 'fadd s41,s42,s43'`
- 浮点寄存器编号超出ARM64的s0-s31有效范围

### 2. 根本原因定位
- **关键洞察**：需要在MIR层面区分寄存器类型，分别为整数和浮点寄存器构建独立的干涉图
- 问题的核心在于寄存器分配阶段没有正确区分寄存器类型

## 🛠️ 解决方案实施

### 1. 干涉图构建的类型分离 ✅

**文件**: `src/target/arm/passes/ARMRegisterAllocator.cpp`

**修复**: `addInterference` 方法
```cpp
// 关键修复：只有相同类型的寄存器才能互相干涉
MIR::VRegType type1 = getVirtualRegisterType(vreg1);
MIR::VRegType type2 = getVirtualRegisterType(vreg2);

if (type1 != type2) {
    // 不同类型的寄存器不干涉（整数寄存器和浮点寄存器使用不同的物理寄存器池）
    return;
}
```

### 2. 寄存器命名修复 ✅

**文件**: `include/target/arm/ARMInstruction.h` 和 `src/target/arm/ARMInstruction.cpp`

**修复**: `ARMOperand::toString()` 和 `toStringR()` 方法
```cpp
case ARMRegType::FLOAT: {
    int sRegNum;
    if (value >= 33 && value <= 64) {
        // 物理浮点寄存器：V0-V31 (枚举值33-64)
        sRegNum = value - 33;  // V0=33对应s0, V8=41对应s8
    } else if (value >= 100) {
        // 虚拟寄存器：直接使用编号（寄存器分配器会处理）
        sRegNum = value;
    } else {
        sRegNum = value;
    }
    return "s" + std::to_string(sRegNum);
}
```

### 3. 浮点立即数常量处理 ✅

**文件**: `src/target/arm/ARMInstrSelect.cpp`

**新增**: `convertFloatOperand` 方法
```cpp
ARMOperand ARMInstrSelect::convertFloatOperand(const MIR::MachineOperand& mirOp, ARMFunction* func, 
                                               std::vector<std::unique_ptr<ARMInstruction>>& armInsts) {
    // 如果不是立即数，直接使用普通的转换
    if (mirOp.getType() != MIR::OperandType::Immediate) {
        return convertOperand(mirOp, func);
    }
    
    // 处理浮点立即数：需要先加载到整数寄存器，然后传输到浮点寄存器
    long imm = mirOp.getImmediate();
    
    // 创建临时整数寄存器来加载立即数
    int tempIntRegNum = func->createTempVirtualRegister();
    auto tempIntReg = ARMOperand::createRegister(tempIntRegNum, false, ARMRegType::INT);
    
    // 生成加载立即数的指令序列
    auto loadSeq = loadImmediate(imm, tempIntRegNum);
    for (auto& inst : loadSeq) {
        armInsts.push_back(std::move(inst));
    }
    
    // 创建临时浮点寄存器
    int tempFloatRegNum = func->createTempVirtualRegister();
    auto tempFloatReg = ARMOperand::createRegister(tempFloatRegNum, false, ARMRegType::FLOAT);
    
    // 生成FMOV指令将整数寄存器内容传输到浮点寄存器
    auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
    fmovInst->addOperand(tempFloatReg);  // 目标浮点寄存器
    fmovInst->addOperand(tempIntReg);    // 源整数寄存器
    armInsts.push_back(std::move(fmovInst));
    
    return tempFloatReg;
}
```

**修改**: FADD指令处理
```cpp
case MIR::MachineOpcode::FADD: {
    auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);
    
    if (mirInst->getNumOperands() >= 3) {
        faddInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
        
        // 处理源操作数，如果是立即数需要特殊处理
        auto src1 = convertFloatOperand(mirInst->getOperand(1), func, armInsts);
        auto src2 = convertFloatOperand(mirInst->getOperand(2), func, armInsts);
        
        faddInst->addOperand(src1); // 源寄存器1
        faddInst->addOperand(src2); // 源寄存器2
    }
    
    armInsts.push_back(std::move(faddInst));
    break;
}
```

### 4. 返回值指令修复 ✅

**修复**: 浮点返回值使用正确的FMOV指令
```cpp
// 从临时寄存器移动到返回寄存器，使用正确的寄存器类型和指令
ARMInstrType moveInstType = (returnRegType == ARMRegType::FLOAT) ? ARMInstrType::FMOV : ARMInstrType::MOV;
auto movInst = std::make_unique<ARMInstruction>(moveInstType);
```

## 🐛 遇到的主要问题

### 1. 方法论问题
- **错误方向**：最初试图通过复杂的寄存器重新映射来解决问题
- **正确方向**：分离干涉图构建 + 修复打印函数

### 2. 技术细节问题
- **临时寄存器编号处理**：需要正确处理不同编号空间的寄存器
- **指令类型选择**：浮点寄存器间移动需要使用FMOV而不是MOV
- **立即数处理**：ARM64中浮点立即数需要通过整数寄存器中转

### 3. 调试过程中的发现
- **负数寄存器编号问题**：临时寄存器编号转换逻辑需要修复
- **MIR层面正确但指令选择阶段出错**：浮点立即数被错误地当作整数处理

## 🎉 最终成果

### 1. 编译链接成功 ✅
- **testdata/functional/96_matrix_add.sy**：编译链接成功
- **test_float_simple.sy**：编译链接运行成功

### 2. 正确的汇编代码生成 ✅
```asm
movz w9, #0
movk w9, #16256
fmov s11, w9        # 正确的浮点寄存器编号
movz w10, #0
movk w10, #16384
fmov s9, w10        # 正确的浮点寄存器编号
fadd s8, s11, s9    # 正确的浮点运算
```

### 3. 系统性解决方案 ✅
- 整数和浮点寄存器有独立的干涉图
- 正确的寄存器命名
- 正确的浮点立即数处理

## 💡 关键洞察

**问题的核心在于寄存器分配阶段没有正确区分寄存器类型**。通过修复干涉图构建逻辑，让整数和浮点寄存器使用独立的分配策略，再配合正确的寄存器命名，问题得到了根本性解决。

这是一个很好的例子，说明了**系统性思考**比**局部修补**更有效。

## 📋 修改文件清单

1. `src/target/arm/passes/ARMRegisterAllocator.cpp` - 干涉图构建修复
2. `include/target/arm/ARMInstruction.h` - 寄存器命名修复
3. `src/target/arm/ARMInstruction.cpp` - 寄存器命名修复
4. `include/target/arm/ARMInstrSelect.h` - 新增convertFloatOperand方法声明
5. `src/target/arm/ARMInstrSelect.cpp` - 浮点立即数处理和返回值修复

## 🧪 测试用例

### 成功的测试用例
```c
// test_float_simple.sy
float main() {
    float a = 1.0;
    float b = 2.0;
    return a + b;
}
```

**结果**: ✅ 编译链接运行成功，输出正确结果

---

**日期**: 2025-07-29  
**状态**: ✅ 完成  
**影响**: ARM编译器浮点寄存器分配问题完全解决
