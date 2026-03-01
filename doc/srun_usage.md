# srun.sh - 增强版单测试用例运行脚本

## 功能概述

`srun.sh` 是基于 `run.sh` 开发的增强版脚本，在原有功能基础上增加了**GCC汇编代码生成和保留**功能。该脚本可以同时生成我们编译器的汇编代码和GCC的汇编代码，便于进行汇编级别的对比分析。

## 主要新增功能

### 1. GCC汇编代码生成
- 自动将SysY源码转换为C代码
- 使用 `aarch64-linux-gnu-gcc -O2 -S` 生成优化的ARM汇编代码
- 汇编文件命名为：`gcc_{文件名}_opt.s`
- 支持跳过GCC汇编生成的选项

### 2. 增强的文件管理
- 在同一输出目录下保留两种汇编代码
- 提供清晰的文件生成信息显示
- 支持灵活的跳过选项组合

## 命令行用法

```bash
./srun.sh <测试文件路径> [选项]
```

### 基本用法
```bash
# 完整运行（生成我们的汇编 + GCC汇编 + 执行测试）
./srun.sh testdata/functional/11_add2.sy

# 只跳过我们编译器的编译
./srun.sh testdata/functional/11_add2.sy --skip-compile

# 只跳过GCC汇编生成
./srun.sh testdata/functional/11_add2.sy --skip-gcc-asm

# 同时跳过两个编译步骤
./srun.sh testdata/functional/11_add2.sy --skip-compile --skip-gcc-asm
```

### 选项说明
- `--skip-compile`: 跳过我们编译器的编译阶段，使用现有的汇编文件
- `--skip-gcc-asm`: 跳过GCC汇编生成阶段
- 两个选项可以同时使用

## 输出文件结构

运行后会在以测试文件名命名的目录下生成以下文件：

```
{测试文件名}/
├── {测试文件名}.sy              # 源文件副本
├── {测试文件名}.in              # 输入文件（如果存在）
├── {测试文件名}.out             # 预期输出文件（如果存在）
├── {测试文件名}.log             # 我们编译器的编译日志
├── {测试文件名}.opt.s           # 我们编译器生成的汇编代码
├── gcc_{测试文件名}_opt.s       # GCC生成的汇编代码 (新增)
└── {测试文件名}.opt.ir          # IR中间代码（如果生成）
```

## 使用场景

### 1. 汇编代码对比分析
```bash
./srun.sh testdata/performance/01_mm1.sy
# 然后对比两个汇编文件：
# - 01_mm1/01_mm1.opt.s (我们的)
# - 01_mm1/gcc_01_mm1_opt.s (GCC的)
```

### 2. 快速汇编修改测试
```bash
# 第一次完整运行
./srun.sh testdata/functional/11_add2.sy

# 手动修改汇编文件后快速测试
./srun.sh testdata/functional/11_add2.sy --skip-compile --skip-gcc-asm
```

### 3. 性能测试与分析
```bash
# 对性能测试用例进行完整分析
./srun.sh testdata/performance/01_mm1.sy
# 会显示：
# - 执行时间
# - 性能得分
# - 生成两种汇编代码供对比
```

## 技术实现细节

### GCC汇编生成流程
1. **语法转换**: 将SysY语法转换为标准C语法
   - `const int` → `#define`
   - 添加必要的函数声明
   - 包含系统头文件

2. **交叉编译**: 使用ARM交叉编译器
   - 编译器: `aarch64-linux-gnu-gcc`
   - 优化级别: `-O2`
   - 目标架构: `-march=armv8-a`
   - 输出汇编: `-S`

3. **错误处理**: 
   - GCC编译失败时显示警告但继续执行
   - 支持跳过GCC汇编生成

### 与原版run.sh的兼容性
- 保持所有原有功能不变
- 新增功能为可选项，不影响原有工作流
- 命令行参数向后兼容

## 实际应用示例

### 示例1：分析矩阵乘法优化
```bash
./srun.sh testdata/performance/01_mm1.sy
cd 01_mm1
# 对比两个汇编文件，分析优化差异
diff 01_mm1.opt.s gcc_01_mm1_opt.s
```

### 示例2：调试编译器问题
```bash
# 生成参考汇编
./srun.sh testdata/functional/problematic_case.sy

# 查看GCC如何处理相同逻辑
cat problematic_case/gcc_problematic_case_opt.s

# 修改我们的汇编后快速验证
./srun.sh testdata/functional/problematic_case.sy --skip-compile --skip-gcc-asm
```

## 注意事项

1. **依赖要求**: 需要安装 `aarch64-linux-gnu-gcc` 交叉编译器
2. **语法限制**: GCC汇编生成依赖于SysY到C的语法转换，复杂语法可能转换失败
3. **性能对比**: GCC汇编仅用于参考，实际性能对比仍以bench.sh的基准数据为准
4. **文件清理**: 脚本会自动清理临时文件，但保留汇编代码和日志文件

## 与其他脚本的配合使用

```bash
# 1. 构建编译器
./compile.sh

# 2. 建立GCC性能基准（用于性能对比）
./bench.sh -g

# 3. 使用srun.sh进行详细分析
./srun.sh testdata/performance/01_mm1.sy

# 4. 批量测试验证
./bench.sh -p
```

这个增强版脚本为编译器开发和优化提供了更强大的分析工具，特别适合需要深入了解汇编级别差异的场景。
