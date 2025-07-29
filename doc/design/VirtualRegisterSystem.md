# 虚拟寄存器编号统一化系统

## 快速参考

### 编号范围一览表

| 寄存器类型 | 编号范围 | 显示格式 | 用途 |
|-----------|----------|----------|------|
| **IR层** | 0-9999 | `%0`, `%1`, `%2`... | LLVM IR虚拟寄存器 |
| **MIR普通** | 10000-19999 | `mir0`, `mir1`, `mir2`... | MIR指令普通寄存器 |
| **MIR临时** | 20000-29999 | `tmp0`, `tmp1`, `tmp2`... | MIR层临时寄存器 |
| **ARM临时** | 30000-39999 | `arm0`, `arm1`, `arm2`... | ARM指令选择临时寄存器 |
| **溢出** | 40000-49999 | `spill0`, `spill1`, `spill2`... | 寄存器分配溢出 |

### 常用API速查

```cpp
// 初始化（在main中调用）
VirtualRegisterManager::initialize();

// 分配寄存器
int mirReg = VirtualRegisterManager::allocateMIRRegister();     // 返回10000, 10001...
int armReg = VirtualRegisterManager::allocateARMTempRegister(); // 返回30000, 30001...

// 格式化输出
std::string name = VRegPrinter::formatVReg(regId);  // 10001 -> "mir1"

// 类型判断
if (VirtualRegisterManager::isMIRRegister(regId)) { /* MIR寄存器 */ }
if (VirtualRegisterManager::isARMTempRegister(regId)) { /* ARM临时寄存器 */ }
```

### 基本使用示例

```cpp
#include "utils/VirtualRegister.h"

// 分配和使用
int reg = VirtualRegisterManager::allocateMIRRegister();
std::string name = VRegPrinter::formatVReg(reg);
Utils::Debug::info("分配寄存器: " + name);  // 输出: "分配寄存器: mir0"
```

### 迁移指南（从旧系统）

```cpp
// 旧代码 ❌
int regNum = mirOp.getVirtualReg() + 100;
std::string name = "v" + std::to_string(def - 100);
if (def >= 2000) { /* 临时寄存器 */ }

// 新代码 ✅
int regNum = mirOp.getVirtualReg();  // 直接使用，无需偏移
std::string name = VRegPrinter::formatVReg(def);
if (VirtualRegisterManager::isARMTempRegister(def)) { /* 临时寄存器 */ }
```

## 概述

本文档描述了编译器中虚拟寄存器编号的统一化系统设计。该系统解决了原有编译器中虚拟寄存器编号混乱、格式不一致、难以调试等问题，提供了统一、清晰、可维护的虚拟寄存器管理机制。

## 设计目标

1. **统一编号范围**：为不同层次的虚拟寄存器分配独立的编号范围
2. **一致的格式化**：所有虚拟寄存器使用统一的打印格式
3. **类型安全**：通过编号范围快速识别寄存器类型
4. **调试友好**：提供清晰易读的寄存器标识
5. **向后兼容**：保持编译器功能完整性

## 编号范围设计

### 范围分配

```cpp
namespace VRegID {
    // 基础范围定义
    static const int IR_BASE = 0;          // IR层虚拟寄存器起始
    static const int MIR_BASE = 10000;     // MIR层普通虚拟寄存器起始
    static const int MIR_TEMP_BASE = 20000; // MIR层临时虚拟寄存器起始
    static const int ARM_TEMP_BASE = 30000; // ARM层临时虚拟寄存器起始
    static const int SPILL_BASE = 40000;    // 溢出寄存器起始
    
    // 范围大小
    static const int RANGE_SIZE = 10000;    // 每个范围的大小
}
```

### 具体范围

| 寄存器类型 | 编号范围 | 显示格式 | 用途 |
|-----------|----------|----------|------|
| **IR层虚拟寄存器** | 0-9999 | `%0`, `%1`, `%2`... | LLVM IR中的虚拟寄存器 |
| **MIR层普通寄存器** | 10000-19999 | `mir0`, `mir1`, `mir2`... | MIR指令中的普通虚拟寄存器 |
| **MIR层临时寄存器** | 20000-29999 | `tmp0`, `tmp1`, `tmp2`... | MIR层临时计算寄存器 |
| **ARM层临时寄存器** | 30000-39999 | `arm0`, `arm1`, `arm2`... | ARM指令选择中的临时寄存器 |
| **溢出寄存器** | 40000-49999 | `spill0`, `spill1`, `spill2`... | 寄存器分配溢出时使用 |

## 核心组件

### 1. VirtualRegisterManager

负责虚拟寄存器的分配和管理。

```cpp
class VirtualRegisterManager {
public:
    // 分配不同类型的虚拟寄存器
    static int allocateIRRegister();
    static int allocateMIRRegister();
    static int allocateMIRTempRegister();
    static int allocateARMTempRegister();
    static int allocateSpillRegister();
    
    // 类型判断函数
    static bool isIRRegister(int regId);
    static bool isMIRRegister(int regId);
    static bool isMIRTempRegister(int regId);
    static bool isARMTempRegister(int regId);
    static bool isSpillRegister(int regId);
    
    // 初始化和重置
    static void initialize();
    static void reset();
};
```

### 2. VRegPrinter

负责虚拟寄存器的统一格式化输出。

```cpp
class VRegPrinter {
public:
    // 主要格式化函数
    static std::string formatVReg(int regId);
    
private:
    // 内部格式化函数
    static std::string formatVRegNormal(int regId);
    static std::string formatVRegDebug(int regId);
};
```

## 设计原理

### 内部存储 vs 外部显示

系统采用"内部绝对ID + 外部相对显示"的设计模式：

- **内部存储**：使用绝对编号（如10001, 30005）确保唯一性和类型安全
- **外部显示**：使用相对编号（如mir1, arm5）提高可读性

### 示例对比

```cpp
// 内部存储的实际ID
IR层: 0, 1, 2, 3...
MIR层普通: 10000, 10001, 10002, 10003...
ARM层临时: 30000, 30001, 30002, 30003...

// 打印输出的相对编号
IR层: %0, %1, %2, %3...
MIR层普通: mir0, mir1, mir2, mir3...
ARM层临时: arm0, arm1, arm2, arm3...
```

### 优势

1. **用户友好**：`mir0`比`mir10000`更直观
2. **调试便利**：开发者更容易理解`mir0`到`mir59`的序列
3. **节省空间**：减少显示长度
4. **传统一致**：与LLVM、GCC等编译器的做法一致

## 使用方法

### 1. 初始化

在编译器启动时调用：

```cpp
int main() {
    VirtualRegisterManager::initialize();
    // ... 编译器主逻辑
    return 0;
}
```

### 2. 分配虚拟寄存器

```cpp
// MIR层分配普通虚拟寄存器
int mirReg = VirtualRegisterManager::allocateMIRRegister();
// 返回: 10000, 10001, 10002...

// ARM层分配临时寄存器
int armReg = VirtualRegisterManager::allocateARMTempRegister();
// 返回: 30000, 30001, 30002...
```

### 3. 格式化输出

```cpp
int regId = 10001;
std::string formatted = VRegPrinter::formatVReg(regId);
// 输出: "mir1"

// 在日志中使用
Utils::Debug::info("创建虚拟寄存器: " + VRegPrinter::formatVReg(regId));
// 输出: "创建虚拟寄存器: mir1"
```

### 4. 类型判断

```cpp
int regId = 30005;
if (VirtualRegisterManager::isARMTempRegister(regId)) {
    // 处理ARM临时寄存器
    Utils::Debug::verbose("处理ARM临时寄存器: " + VRegPrinter::formatVReg(regId));
    // 输出: "处理ARM临时寄存器: arm5"
}
```

## 文件结构

### 头文件

- `include/utils/VirtualRegister.h` - 主要接口定义

### 实现文件

- `src/utils/VirtualRegister.cpp` - 核心实现

### 集成点

系统已集成到以下组件中：

1. **MIR生成器** (`src/mir/MIRGen.cpp`)
2. **ARM指令选择** (`src/target/arm/ARMInstrSelect.cpp`)
3. **寄存器分配器** (`src/target/arm/passes/ARMRegisterAllocator.cpp`)
4. **活跃性分析** (`src/target/arm/passes/analysis/ARMLivenessAnalysis.cpp`)
5. **分析信息输出** (`src/target/arm/passes/analysis/ARMAnalysisInfo.cpp`)

## 内存操作数格式化

系统还统一了内存操作数的格式化：

### 修复前
```mir
store #1, [%10001,#0]  // 错误的%格式
load %10002, [%10001,#0]
```

### 修复后
```mir
store #1, [mir1,#0]    // 正确的mir格式
load mir2, [mir1,#0]
```

## 测试验证

系统已通过以下测试用例验证：

1. **简单函数调用** (`09_func_defn.sy`)
2. **复杂数组操作** (`05_arr_defn4.sy`) - 868个虚拟寄存器
3. **复杂控制流** (`25_while_if.sy`) - while循环、嵌套if语句

### 测试结果示例

```log
[INFO] 创建虚拟寄存器: mir0 (i32) 在函数 main
[VERBOSE] OperandFactory: creating virtual register mir0 (i32)
[VERBOSE] 添加指令到基本块 entry: alloca mir0, #32
[VERBOSE] OperandFactory: creating memory operand [mir1,#0]
[DEBUG] 定义: mir0 mir2 mir3 mir4 tmp0
[DEBUG] 使用: mir1 mir5 arm0 arm1
[VERBOSE] 为寄存器 mir0 分配颜色 0
[VERBOSE] 为寄存器 arm0 分配颜色 1
```

## 扩展性

系统设计具有良好的扩展性：

### 添加新的寄存器类型

1. 在`VRegID`命名空间中定义新的基础范围
2. 在`VirtualRegisterManager`中添加分配和判断函数
3. 在`VRegPrinter`中添加格式化逻辑

### 示例：添加GPU寄存器类型

```cpp
namespace VRegID {
    static const int GPU_BASE = 50000;  // GPU寄存器起始
}

// VirtualRegisterManager中添加
static int allocateGPURegister();
static bool isGPURegister(int regId);

// VRegPrinter中添加
if (regId >= VRegID::GPU_BASE && regId < VRegID::GPU_BASE + VRegID::RANGE_SIZE) {
    return "gpu" + std::to_string(regId - VRegID::GPU_BASE);
}
```

## 最佳实践

1. **始终使用VirtualRegisterManager分配寄存器**，不要手动计算ID
2. **使用VRegPrinter格式化输出**，保持一致性
3. **使用类型判断函数**，而不是硬编码范围检查
4. **在函数开始时调用initialize()**，确保计数器正确初始化
5. **在调试日志中使用统一格式**，便于问题排查

## 维护注意事项

1. **范围冲突**：添加新类型时确保范围不重叠
2. **计数器重置**：在需要时调用reset()函数
3. **线程安全**：当前实现不是线程安全的，多线程环境需要加锁
4. **内存管理**：系统使用静态变量，无需手动释放内存

## 总结

虚拟寄存器编号统一化系统成功解决了原有编译器中的寄存器编号混乱问题，提供了：

✅ **统一的虚拟寄存器管理**  
✅ **清晰的编号范围划分**  
✅ **一致的打印格式**  
✅ **正确的内存操作数格式化**  
✅ **完整的编译流程支持**  
✅ **向后兼容性**  

该系统不仅提高了代码的可读性和可维护性，还为未来的扩展提供了良好的基础架构。

## 技术实现细节

### 计数器管理

系统使用静态计数器跟踪每种类型寄存器的分配：

```cpp
// 内部计数器（私有静态变量）
static int nextIRRegId = VRegID::IR_BASE;
static int nextMIRRegId = VRegID::MIR_BASE;
static int nextMIRTempRegId = VRegID::MIR_TEMP_BASE;
static int nextARMTempRegId = VRegID::ARM_TEMP_BASE;
static int nextSpillRegId = VRegID::SPILL_BASE;
```

### 分配算法

每次分配时简单递增计数器：

```cpp
int VirtualRegisterManager::allocateMIRRegister() {
    int regId = nextMIRRegId++;
    if (regId >= VRegID::MIR_BASE + VRegID::RANGE_SIZE) {
        throw std::runtime_error("MIR寄存器编号超出范围");
    }
    return regId;
}
```

### 类型判断优化

使用范围检查进行快速类型判断：

```cpp
bool VirtualRegisterManager::isMIRRegister(int regId) {
    return regId >= VRegID::MIR_BASE &&
           regId < VRegID::MIR_BASE + VRegID::RANGE_SIZE;
}
```

## 与原有系统的对比

### 修复前的问题

1. **编号混乱**：
   ```cpp
   // 旧系统中的混乱编号
   int regNum = mirOp.getVirtualReg() + 100;  // 硬编码偏移
   std::string name = "v" + std::to_string(def - 100);  // 减法操作
   if (def >= 2000) { /* 硬编码范围判断 */ }
   ```

2. **格式不一致**：
   ```cpp
   // 不同地方使用不同格式
   "v" + std::to_string(regId - 100)    // 某些地方
   "vreg" + std::to_string(regId)       // 另一些地方
   "%10001"                             // MIR文件中错误格式
   ```

3. **调试困难**：
   ```log
   // 旧日志输出
   定义: v10001 v10002 v29900
   使用: v10003 v29901
   ```

### 修复后的改进

1. **统一编号**：
   ```cpp
   // 新系统中的统一管理
   int regId = VirtualRegisterManager::allocateMIRRegister();
   std::string name = VRegPrinter::formatVReg(regId);
   if (VirtualRegisterManager::isMIRRegister(regId)) { /* 语义化判断 */ }
   ```

2. **一致格式**：
   ```cpp
   // 所有地方使用统一格式化
   VRegPrinter::formatVReg(regId)  // 统一入口
   ```

3. **清晰调试**：
   ```log
   // 新日志输出
   定义: mir1 mir2 arm0
   使用: mir3 arm1
   ```

## 性能考虑

### 时间复杂度

- **分配操作**：O(1) - 简单的计数器递增
- **类型判断**：O(1) - 范围检查
- **格式化**：O(1) - 简单的字符串拼接

### 空间复杂度

- **内存开销**：极小 - 只有几个静态整数变量
- **字符串缓存**：无 - 每次格式化都重新生成（可优化）

### 优化建议

1. **字符串缓存**：对于频繁使用的寄存器ID，可以缓存格式化结果
2. **批量分配**：对于需要大量寄存器的场景，可以实现批量分配接口
3. **内存池**：对于字符串对象，可以使用内存池减少分配开销

## 错误处理

### 范围溢出检查

```cpp
int VirtualRegisterManager::allocateMIRRegister() {
    if (nextMIRRegId >= VRegID::MIR_BASE + VRegID::RANGE_SIZE) {
        throw std::runtime_error("MIR寄存器编号超出范围，已分配: " +
                               std::to_string(nextMIRRegId - VRegID::MIR_BASE) +
                               " 个寄存器");
    }
    return nextMIRRegId++;
}
```

### 无效ID处理

```cpp
std::string VRegPrinter::formatVReg(int regId) {
    if (regId < 0) {
        return "invalid_reg_" + std::to_string(regId);
    }

    // 尝试各种类型的格式化
    std::string result = formatVRegNormal(regId);
    if (result.empty()) {
        return "unknown_reg_" + std::to_string(regId);
    }
    return result;
}
```

## 调试支持

### 详细日志模式

系统支持详细的调试日志：

```cpp
// 在分配时记录详细信息
int regId = VirtualRegisterManager::allocateMIRRegister();
Utils::Debug::verbose("分配MIR寄存器: " + VRegPrinter::formatVReg(regId) +
                     " (内部ID: " + std::to_string(regId) + ")");
```

### 统计信息

```cpp
// 可以添加统计功能
class VirtualRegisterManager {
public:
    static void printStatistics() {
        Utils::Debug::info("寄存器分配统计:");
        Utils::Debug::info("  IR寄存器: " + std::to_string(nextIRRegId - VRegID::IR_BASE));
        Utils::Debug::info("  MIR寄存器: " + std::to_string(nextMIRRegId - VRegID::MIR_BASE));
        Utils::Debug::info("  ARM临时寄存器: " + std::to_string(nextARMTempRegId - VRegID::ARM_TEMP_BASE));
    }
};
```

## 集成指南

### 新组件集成

如果要在新的编译器组件中使用虚拟寄存器系统：

1. **包含头文件**：
   ```cpp
   #include "utils/VirtualRegister.h"
   ```

2. **分配寄存器**：
   ```cpp
   int regId = VirtualRegisterManager::allocateMIRRegister();
   ```

3. **格式化输出**：
   ```cpp
   std::string regName = VRegPrinter::formatVReg(regId);
   Utils::Debug::info("使用寄存器: " + regName);
   ```

4. **类型判断**：
   ```cpp
   if (VirtualRegisterManager::isMIRRegister(regId)) {
       // MIR寄存器特定处理
   }
   ```

### 现有代码迁移

迁移现有代码到新系统：

1. **替换硬编码偏移**：
   ```cpp
   // 旧代码
   int regNum = mirOp.getVirtualReg() + 100;

   // 新代码
   int regNum = mirOp.getVirtualReg();  // 直接使用，无需偏移
   ```

2. **替换格式化代码**：
   ```cpp
   // 旧代码
   std::string name = "v" + std::to_string(regId - 100);

   // 新代码
   std::string name = VRegPrinter::formatVReg(regId);
   ```

3. **替换类型判断**：
   ```cpp
   // 旧代码
   if (regId >= 2000) { /* 临时寄存器 */ }

   // 新代码
   if (VirtualRegisterManager::isARMTempRegister(regId)) { /* 临时寄存器 */ }
   ```

## 未来扩展计划

### 短期计划

1. **线程安全支持**：添加互斥锁保护静态变量
2. **性能优化**：实现字符串缓存机制
3. **更多统计信息**：添加寄存器使用情况统计

### 长期计划

1. **寄存器回收**：实现寄存器ID的回收和重用机制
2. **类型系统扩展**：支持更细粒度的寄存器类型分类
3. **配置化范围**：允许通过配置文件调整编号范围

## 常见问题解答

### Q: 为什么不使用连续编号？
A: 分段编号提供了类型安全和快速类型识别能力，便于调试和维护。

### Q: 范围大小为什么是10000？
A: 10000提供了足够的编号空间，同时保持了良好的可读性。实际使用中很少超过几百个寄存器。

### Q: 如何处理编号溢出？
A: 系统会抛出异常。如果遇到溢出，可以增加RANGE_SIZE或优化寄存器使用。

### Q: 是否支持寄存器重命名？
A: 当前版本不支持。寄存器一旦分配就保持固定ID，直到编译结束。

### Q: 如何调试寄存器分配问题？
A: 使用详细日志模式，查看寄存器分配和使用的完整过程。

## 完整代码示例

### 基本使用示例

```cpp
#include "utils/VirtualRegister.h"
#include "Debug.h"

void exampleUsage() {
    // 1. 初始化系统
    VirtualRegisterManager::initialize();

    // 2. 分配不同类型的寄存器
    int mirReg1 = VirtualRegisterManager::allocateMIRRegister();    // 返回 10000
    int mirReg2 = VirtualRegisterManager::allocateMIRRegister();    // 返回 10001
    int armReg1 = VirtualRegisterManager::allocateARMTempRegister(); // 返回 30000

    // 3. 格式化输出
    Utils::Debug::info("分配的寄存器:");
    Utils::Debug::info("  " + VRegPrinter::formatVReg(mirReg1));    // 输出: mir0
    Utils::Debug::info("  " + VRegPrinter::formatVReg(mirReg2));    // 输出: mir1
    Utils::Debug::info("  " + VRegPrinter::formatVReg(armReg1));    // 输出: arm0

    // 4. 类型判断
    if (VirtualRegisterManager::isMIRRegister(mirReg1)) {
        Utils::Debug::info(VRegPrinter::formatVReg(mirReg1) + " 是MIR寄存器");
    }

    if (VirtualRegisterManager::isARMTempRegister(armReg1)) {
        Utils::Debug::info(VRegPrinter::formatVReg(armReg1) + " 是ARM临时寄存器");
    }
}
```

### MIR指令生成示例

```cpp
// 在MIR指令生成中的使用
void generateMIRInstruction() {
    // 分配目标寄存器
    int destReg = VirtualRegisterManager::allocateMIRRegister();
    int srcReg1 = VirtualRegisterManager::allocateMIRRegister();
    int srcReg2 = VirtualRegisterManager::allocateMIRRegister();

    // 生成指令字符串
    std::string instruction = "add " + VRegPrinter::formatVReg(destReg) +
                             ", " + VRegPrinter::formatVReg(srcReg1) +
                             ", " + VRegPrinter::formatVReg(srcReg2);

    // 输出: "add mir0, mir1, mir2"
    Utils::Debug::info("生成指令: " + instruction);
}
```

### 寄存器分配器集成示例

```cpp
// 在寄存器分配器中的使用
void processRegisterAllocation(const std::vector<int>& virtualRegs) {
    for (int regId : virtualRegs) {
        std::string regName = VRegPrinter::formatVReg(regId);

        if (VirtualRegisterManager::isMIRRegister(regId)) {
            Utils::Debug::verbose("处理MIR寄存器: " + regName);
            // MIR寄存器特定处理逻辑
        } else if (VirtualRegisterManager::isARMTempRegister(regId)) {
            Utils::Debug::verbose("处理ARM临时寄存器: " + regName);
            // ARM临时寄存器特定处理逻辑
        } else {
            Utils::Debug::warn("未知寄存器类型: " + regName);
        }
    }
}
```

## 配置和定制

### 编译时配置

可以通过修改头文件中的常量来调整系统配置：

```cpp
// include/utils/VirtualRegister.h
namespace VRegID {
    // 可以根据需要调整这些值
    static const int RANGE_SIZE = 10000;    // 增大以支持更多寄存器
    static const int MIR_BASE = 10000;      // 调整起始位置
    static const int ARM_TEMP_BASE = 30000; // 调整ARM寄存器起始位置
}
```

### 运行时配置

```cpp
// 可以添加运行时配置支持
class VirtualRegisterConfig {
public:
    static void setRangeSize(int size) { rangeSize = size; }
    static void setMIRBase(int base) { mirBase = base; }
    static int getRangeSize() { return rangeSize; }
    static int getMIRBase() { return mirBase; }

private:
    static int rangeSize;
    static int mirBase;
};
```

### 调试配置

```cpp
// 可以通过环境变量或配置文件控制调试输出
void configureDebugOutput() {
    if (std::getenv("VREG_DEBUG")) {
        // 启用详细的虚拟寄存器调试输出
        VirtualRegisterManager::setDebugMode(true);
    }
}
```

## 版本历史

### v1.0 (当前版本)
- ✅ 基本的虚拟寄存器编号统一化
- ✅ 五种寄存器类型支持
- ✅ 统一的格式化输出
- ✅ 完整的编译器集成
- ✅ 内存操作数格式修复

## 贡献指南

### 代码风格

1. **命名约定**：
   - 类名使用PascalCase：`VirtualRegisterManager`
   - 函数名使用camelCase：`allocateMIRRegister`
   - 常量使用UPPER_CASE：`MIR_BASE`

2. **注释要求**：
   - 所有公共接口必须有详细注释
   - 复杂逻辑需要内联注释
   - 使用中文注释便于理解

3. **错误处理**：
   - 使用异常处理范围溢出
   - 提供有意义的错误消息
   - 记录错误日志

