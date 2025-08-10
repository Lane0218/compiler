# 🚀 编译器自动并行化Pass集合

本目录包含了完整的编译器自动并行化优化Pass实现。

## 📁 文件结构

```
Parallelization/
├── README.md                      # 本文档
├── LoopSimplify.h                # 循环规范化Pass
├── ParallelizabilityAnalysis.h   # 并行化可行性分析Pass
├── LoopBodyExtract.h             # 循环体提取Pass
└── LoopParallel.h                # 并行调度生成Pass
```

## 🔧 Pass功能说明

### 1. **LoopSimplify.h** - 循环规范化
- **功能**: 将循环转换为规范形式，便于后续分析
- **主要任务**:
  - 确保循环有唯一的preheader
  - 确保循环有唯一的backedge
  - 确保循环有专用的出口块
  - 检测归纳变量和循环边界
- **输出**: 规范化的循环结构信息

### 2. **ParallelizabilityAnalysis.h** - 并行化可行性分析
- **功能**: 分析循环是否适合并行化
- **主要任务**:
  - 内存依赖分析
  - 循环携带依赖检测
  - 归约变量识别
  - 并行化收益评估
- **输出**: 并行化决策和策略信息

### 3. **LoopBodyExtract.h** - 循环体提取
- **功能**: 将循环体提取为独立函数
- **主要任务**:
  - 分析需要捕获的变量
  - 创建循环体函数
  - 创建并行体函数
  - 处理参数传递
- **输出**: 提取的循环体函数和并行体函数

### 4. **LoopParallel.h** - 并行调度生成
- **功能**: 生成并行执行的调度代码
- **主要任务**:
  - 生成线程创建代码
  - 生成工作分块代码
  - 生成同步和等待代码
  - 处理归约变量合并
- **输出**: 完整的并行执行代码

## 🔄 Pass执行顺序

```
1. LoopSimplify          → 循环规范化
2. ParallelizabilityAnalysis → 并行化分析
3. LoopBodyExtract       → 循环体提取
4. LoopParallel          → 并行调度生成
```

## 🎯 支持的并行化模式

- **简单并行化**: 无依赖的循环直接并行
- **归约并行化**: 包含归约操作的循环并行
- **流水线并行化**: 循环间流水线并行

## 🔧 支持的运行时

- **Clone-based**: 基于Linux clone系统调用
- **Pthread**: 基于POSIX线程
- **OpenMP**: 基于OpenMP指令
- **Custom**: 自定义运行时

## ⚠️ 当前状态

- **架构设计**: ✅ 完成
- **接口定义**: ✅ 完成
- **基础实现**: ✅ 完成
- **编译状态**: ⚠️ 暂时禁用（等待API修复）
- **测试验证**: ⏳ 待完成

## 🚀 使用方法

当Pass修复完成后，可以在IROptimizer.cpp中启用：

```cpp
// 启用并行化Pass管线
passManager->addPass(std::make_unique<LoopSimplifyPass>());
passManager->addPass(std::make_unique<ParallelizabilityAnalysisPass>());
passManager->addPass(std::make_unique<LoopBodyExtractPass>());
passManager->addPass(std::make_unique<LoopParallelPass>());
```

## 📝 开发说明

- 所有Pass都继承自`GenericPass<sysy::Function>`
- Pass间通过分析结果进行数据传递
- 支持详细的调试输出和性能统计
- 遵循LLVM Pass设计模式

## 🔗 相关文件

- **实现文件**: `src/ir/passes/Parallelization/`
- **分析文件**: `src/ir/analysis/ParallelizabilityAnalysis.cpp`
- **运行时接口**: `include/runtime/ParallelRuntime.h`
- **集成代码**: `src/ir/IROptimizer.cpp`
