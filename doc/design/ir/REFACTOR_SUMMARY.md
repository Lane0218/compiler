# IR Pass 框架重构总结

## 重构目标

实现一个清晰、解耦的分析信息管理机制，集中管理各种分析结果（循环分析、支配树、调用图、副作用等），并通过 `IRPassInfoManager` 统一分发给各个 Pass。

## 架构设计

### 1. 核心设计原则

- **单一职责**：每个类只负责一个明确的功能
- **依赖倒置**：Pass 依赖抽象的分析接口，不直接依赖具体分析器
- **模板化**：使用模板基类减少重复代码
- **统一管理**：所有分析信息通过 `IRPassInfoManager` 统一管理

### 2. 类继承关系

```
AnalysisInfo<T> (模板基类)
├── ModuleAnalysisInfo (T = Module)
│   ├── CallGraphInfo
│   └── SideEffectInfo
└── FunctionAnalysisInfo (T = Function)
    ├── LoopInfo
    └── DomTreeInfo

Pass (基类)
└── GenericPass<PassType> (模板基类)
    ├── ModulePass
    ├── FunctionPass
    └── BasicBlockPass
```

### 3. 文件结构和职责

#### `include/ir/IRPassInfo.h`
- **职责**：定义所有分析数据结构
- **包含**：
  - 模板基类 `AnalysisInfo<T>`
  - 统一的 `Loop` 结构体
  - 所有分析信息类（`LoopInfo`, `DomTreeInfo`, `CallGraphInfo`, `SideEffectInfo`）
  - `IRPassInfoManager` 类声明

#### `include/ir/analysis/DominatorTree.h`
- **职责**：只做分析实现，不定义数据结构
- **包含**：
  - `DominatorTree` 分析器类
  - 分析算法实现
  - 分析结果写入 `DomTreeInfo`

#### `include/ir/analysis/LoopAnalysis.h`
- **职责**：只做分析实现，不定义数据结构
- **包含**：
  - `LoopAnalysis` 分析器类
  - 循环检测算法
  - 分析结果写入 `LoopInfo`

#### `include/ir/IRPassManager.h`
- **职责**：Pass 管理和调度
- **包含**：
  - `Pass` 基类
  - 模板化的 `GenericPass<PassType>`
  - `IRPassManager` 类

## 依赖关系

### 头文件依赖
```
IRPassInfo.h (核心数据结构)
├── IR.h (基础 IR 定义)

DominatorTree.h
├── IR.h
└── IRPassInfo.h

LoopAnalysis.h
├── IR.h
└── IRPassInfo.h

IRPassManager.h
├── IR.h
└── IRPassInfo.h

LoopOptimization.h
├── IR.h
├── IRPassManager.h
└── IRPassInfo.h
```

### 运行时依赖
```
IRPassManager
├── IRPassInfoManager (创建和管理)
    ├── LoopInfo (按需创建)
    ├── DomTreeInfo (按需创建)
    ├── CallGraphInfo (按需创建)
    └── SideEffectInfo (按需创建)

Pass
└── IRPassInfoManager (通过指针访问)

LoopOptimizationPass
└── IRPassInfoManager (获取分析结果)
```

## 使用方式

### 1. 创建 Pass 管理器
```cpp
auto module = std::make_unique<sysy::Module>("example");
IRPassManager passManager(module.get());
```

### 2. 添加 Pass
```cpp
auto loopOptPass = std::make_unique<LoopOptimizationPass>();
passManager.addPass(std::move(loopOptPass));
```

### 3. 运行 Pass
```cpp
passManager.run(); // 自动注入 PassInfoManager 并运行所有 Pass
```

### 4. Pass 中获取分析结果
```cpp
class MyPass : public FunctionPass {
    bool runOnFunction() override {
        auto* passInfoManager = getPassInfoManager();
        auto* loopInfo = passInfoManager->getLoopInfo(currentFunction);
        auto* domTreeInfo = passInfoManager->getDomTreeInfo(currentFunction);
        
        // 使用分析结果进行优化
        return true;
    }
};
```

### 5. 直接使用分析结果
```cpp
IRPassInfoManager infoManager(module.get());
auto* loopInfo = infoManager.getLoopInfo(function);
auto* domTreeInfo = infoManager.getDomTreeInfo(function);
```

## 优势

### 1. 解耦设计
- Pass 不直接创建分析器
- 分析器不持有数据，只做分析
- 数据结构与分析逻辑分离

### 2. 统一管理
- 所有分析信息通过 `IRPassInfoManager` 管理
- 自动缓存和刷新机制
- 按需构建分析结果

### 3. 模板化设计
- `AnalysisInfo<T>` 模板基类减少重复代码
- `GenericPass<PassType>` 自动推断 Pass 类型
- 类型安全的 Pass 系统

### 4. 易于扩展
- 添加新的分析类型只需继承 `AnalysisInfo<T>`
- 添加新的 Pass 类型只需继承 `GenericPass<PassType>`
- 清晰的接口定义便于测试和维护

## 注意事项

### 1. 循环依赖避免
- 分析器头文件只包含必要的依赖
- 使用前向声明减少编译依赖
- 数据结构定义集中在 `IRPassInfo.h`

### 2. 内存管理
- 使用智能指针管理对象生命周期
- `IRPassInfoManager` 负责管理所有分析信息
- Pass 通过指针访问，不拥有分析结果

### 3. 性能考虑
- 分析结果按需构建和缓存
- 提供 `refresh()` 和 `clear()` 方法
- 支持增量更新（待实现）

## 后续改进

1. **增量分析**：支持分析结果的增量更新
2. **分析依赖**：实现分析之间的依赖关系管理
3. **并行分析**：支持并行构建分析结果
4. **分析验证**：添加分析结果的正确性验证
5. **调试支持**：增强调试和可视化功能 