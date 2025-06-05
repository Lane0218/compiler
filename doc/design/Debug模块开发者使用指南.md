# Debug 模块开发者使用指南

## 🎯 Debug 模块的作用

Debug 模块为编译器开发者提供了统一的调试输出接口，帮助：
- **跟踪编译流程**：了解每个阶段的执行情况
- **定位问题**：快速找到出错的位置和原因
- **性能分析**：监控各阶段的执行时间
- **开发调试**：输出中间变量和状态信息

## 📚 基本使用方法

### 1. 包含头文件
```cpp
#include "utils/Debug.h"
```

### 2. 基本调试输出
```cpp
// 在 MIRBuilder.cpp 中
#include "utils/Debug.h"

void MIRBuilder::lowerFunction(Function* irFunc) {
    // 信息级别输出
    Utils::Debug::info("开始转换函数: " + irFunc->getName());
    
    // 调试级别输出
    Utils::Debug::debug("函数参数数量: " + std::to_string(irFunc->getParameterCount()));
    
    // 详细调试输出
    Utils::Debug::verbose("函数类型: " + irFunc->getType()->toString());
    
    // 警告输出
    if (irFunc->getParameterCount() > 10) {
        Utils::Debug::warn("函数参数过多，可能影响性能");
    }
    
    // 错误输出
    if (!irFunc->hasBody()) {
        Utils::Debug::error("函数缺少函数体: " + irFunc->getName());
        return;
    }
}
```

## 🏷️ 使用分类标签

### 按模块分类调试
```cpp
// 在 MIRBuilder.cpp 中
void MIRBuilder::lowerInstruction(Instruction* inst) {
    DEBUG_INFO_CAT(Utils::DebugCategory::IR_TO_MIR, 
                   "转换指令: " + inst->getOpcodeName());
    
    switch (inst->getOpcode()) {
    case Instruction::Add:
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_TO_MIR, 
                        "处理加法指令");
        lowerAddInst(cast<AddInst>(inst));
        break;
    case Instruction::Load:
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_TO_MIR, 
                        "处理加载指令");
        lowerLoadInst(cast<LoadInst>(inst));
        break;
    }
    
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::IR_TO_MIR, 
                      "指令转换完成");
}
```

### 在 ARM 代码生成中使用
```cpp
// 在 ARMCodeGen.cpp 中
void ARMCodeGen::generateInstruction(MIR::MachineInstruction* instr) {
    DEBUG_INFO_CAT(Utils::DebugCategory::CODE_GEN, 
                   "生成ARM指令: " + opcodeToString(instr->getOpcode()));
    
    switch (instr->getOpcode()) {
    case MIR::MachineOpcode::ADD:
        DEBUG_DEBUG_CAT(Utils::DebugCategory::CODE_GEN, 
                        "生成ADD指令");
        generateAddInstruction(instr);
        break;
    case MIR::MachineOpcode::LOAD:
        DEBUG_DEBUG_CAT(Utils::DebugCategory::CODE_GEN, 
                        "生成LDR指令");
        generateLoadInstruction(instr);
        break;
    }
}

void ARMCodeGen::generateAddInstruction(MIR::MachineInstruction* instr) {
    auto& operands = instr->getOperands();
    
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::CODE_GEN, 
                      "ADD指令操作数数量: " + std::to_string(operands.size()));
    
    for (size_t i = 0; i < operands.size(); ++i) {
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::CODE_GEN, 
                          "操作数[" + std::to_string(i) + "]: " + 
                          operands[i].toString());
    }
    
    // 生成实际的ARM指令
    std::string armInstr = "add r" + std::to_string(getReg(operands[0])) + 
                          ", r" + std::to_string(getReg(operands[1])) + 
                          ", r" + std::to_string(getReg(operands[2]));
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::CODE_GEN, 
                    "生成的ARM指令: " + armInstr);
    
    outputInstructions.push_back(armInstr);
}
```

## 🔍 实际开发场景示例

### 场景1：调试 IR 到 MIR 转换问题
```cpp
// 在 MIRBuilder.cpp 中调试类型转换问题
MIR::VRegType MIRBuilder::getVRegTypeFromIRType(Type* irType) {
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::IR_TO_MIR, 
                      "转换IR类型: " + irType->toString());
    
    if (irType->isIntegerType()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_TO_MIR, 
                        "识别为整数类型");
        return MIR::VRegType::Integer;
    } else if (irType->isFloatType()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_TO_MIR, 
                        "识别为浮点类型");
        return MIR::VRegType::Float;
    } else if (irType->isPointerType()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_TO_MIR, 
                        "识别为指针类型");
        return MIR::VRegType::Pointer;
    } else {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_TO_MIR, 
                       "未知类型，默认为整数: " + irType->toString());
        return MIR::VRegType::Integer;
    }
}
```

### 场景2：调试寄存器分配问题
```cpp
// 在 RegisterAllocator.cpp 中
void RegisterAllocator::allocateRegister(int virtualReg) {
    DEBUG_INFO_CAT(Utils::DebugCategory::REG_ALLOC, 
                   "分配虚拟寄存器: v" + std::to_string(virtualReg));
    
    // 检查可用的物理寄存器
    auto availableRegs = getAvailableRegisters();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::REG_ALLOC, 
                    "可用物理寄存器数量: " + std::to_string(availableRegs.size()));
    
    if (availableRegs.empty()) {
        DEBUG_WARN_CAT(Utils::DebugCategory::REG_ALLOC, 
                       "无可用寄存器，需要溢出");
        spillRegister(virtualReg);
        return;
    }
    
    int physReg = availableRegs[0];
    allocation[virtualReg] = physReg;
    
    DEBUG_INFO_CAT(Utils::DebugCategory::REG_ALLOC, 
                   "v" + std::to_string(virtualReg) + " -> r" + std::to_string(physReg));
}
```

### 场景3：调试汇编输出问题
```cpp
// 在 ARMAsmPrinter.cpp 中
std::string ARMAsmPrinter::printFunction(const MIR::MachineFunction* func) {
    DEBUG_INFO_CAT(Utils::DebugCategory::ASM_PRINT, 
                   "输出函数: " + func->getName());
    
    std::ostringstream oss;
    oss << func->getName() << ":\n";
    
    for (const auto& block : func->getBasicBlocks()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, 
                        "输出基本块: " + block->getName());
        
        oss << block->getName() << ":\n";
        
        for (const auto& instr : block->getInstructions()) {
            std::string asmInstr = printInstruction(instr.get());
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, 
                              "输出指令: " + asmInstr);
            oss << "    " << asmInstr << "\n";
        }
    }
    
    DEBUG_INFO_CAT(Utils::DebugCategory::ASM_PRINT, 
                   "函数输出完成，共 " + 
                   std::to_string(func->getInstructionCount()) + " 条指令");
    
    return oss.str();
}
```

## 🎛️ 条件调试

### 基于条件的调试输出
```cpp
// 在复杂的循环中使用条件调试
void MIRBuilder::processInstructions(const std::vector<Instruction*>& instructions) {
    for (size_t i = 0; i < instructions.size(); ++i) {
        auto* inst = instructions[i];
        
        // 只在处理特定指令时输出详细信息
        DEBUG_IF(inst->getOpcode() == Instruction::Call, 
                 Utils::DebugLevel::DEBUG,
                 "处理函数调用指令: " + inst->toString());
        
        // 每处理100条指令输出一次进度
        if (i % 100 == 0) {
            DEBUG_INFO_CAT(Utils::DebugCategory::IR_TO_MIR, 
                           "已处理 " + std::to_string(i) + "/" + 
                           std::to_string(instructions.size()) + " 条指令");
        }
        
        lowerInstruction(inst);
    }
}
```

## 📊 性能调试示例

### 测量执行时间
```cpp
// 在关键函数中测量性能
void Backend::compile(Module* module) {
    auto startTime = std::chrono::high_resolution_clock::now();
    
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, "开始编译模块");
    
    // IR to MIR
    auto mirStart = std::chrono::high_resolution_clock::now();
    MIRBuilder builder;
    auto machineModule = builder.lowerModule(module);
    auto mirEnd = std::chrono::high_resolution_clock::now();
    
    auto mirTime = std::chrono::duration_cast<std::chrono::milliseconds>(mirEnd - mirStart);
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, 
                   "IR->MIR 转换耗时: " + std::to_string(mirTime.count()) + "ms");
    
    // Code generation
    auto codegenStart = std::chrono::high_resolution_clock::now();
    ARMCodeGen codegen;
    std::string assembly = codegen.generateAssembly(machineModule.get());
    auto codegenEnd = std::chrono::high_resolution_clock::now();
    
    auto codegenTime = std::chrono::duration_cast<std::chrono::milliseconds>(codegenEnd - codegenStart);
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, 
                   "代码生成耗时: " + std::to_string(codegenTime.count()) + "ms");
    
    auto totalTime = std::chrono::duration_cast<std::chrono::milliseconds>(codegenEnd - startTime);
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, 
                   "总编译耗时: " + std::to_string(totalTime.count()) + "ms");
}
```

## 🎯 调试级别使用建议

### 不同级别的使用场景
```cpp
// ERROR: 严重错误，编译无法继续
DEBUG_ERROR("致命错误: 无法打开输入文件");

// WARN: 警告，可能的问题但不影响编译
DEBUG_WARN("函数参数过多，可能影响性能");

// INFO: 重要信息，编译流程的关键步骤
DEBUG_INFO("开始IR到MIR转换");

// DEBUG: 调试信息，用于开发时定位问题
DEBUG_DEBUG("创建虚拟寄存器: v" + std::to_string(regId));

// VERBOSE: 详细信息，包含大量细节
DEBUG_VERBOSE("指令操作数: " + operand.toString());
```

## 🚀 实际使用命令

```bash
# 基本调试
./sysyc test.sy -d

# 详细调试
./sysyc test.sy -v

# 调试并保存日志
./sysyc test.sy -v -l debug.log

# 只看特定阶段的调试信息（通过日志文件过滤）
./sysyc test.sy -v -l debug.log
grep "IR->MIR" debug.log

# 生成MIR时的详细调试
./sysyc test.sy --emit-mir -v
```

这样的调试系统让你能够清楚地看到编译器每一步在做什么，快速定位问题所在！