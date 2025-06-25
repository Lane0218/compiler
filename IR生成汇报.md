# SysY编译器IR生成部分汇报

## 1. 整体架构

### 1.1 设计理念
我们的IR生成器采用访问者模式（Visitor Pattern）设计，通过继承ANTLR4生成的访问者基类，实现对SysY语法树的遍历和IR代码生成。整个系统分为四个核心模块：

- **SysYIRGenerator.cpp**: 主控制器，负责模块、函数、基本块等高层结构的生成
- **SysYDecl.cpp**: 声明处理模块，处理变量声明、常量声明和数组初始化
- **SysYStmt.cpp**: 语句处理模块，处理控制流语句（if、while、break、continue等）
- **SysYExp.cpp**: 表达式处理模块，处理各种表达式和运算符

### 1.2 核心数据结构
- **Module**: 表示整个编译单元，包含全局变量和函数
- **Function**: 表示函数，包含参数列表、返回类型和基本块
- **BasicBlock**: 表示基本块，包含指令序列
- **Value**: 所有IR值的基类，包括常量、变量、指令等
- **Type**: 类型系统，支持int、float、指针、数组等类型

## 2. 核心模块详解

### 2.1 主控制器模块（SysYIRGenerator.cpp）

#### 2.1.1 总体组织逻辑

`SysYIRGenerator.cpp`作为IR生成器的核心控制器，采用了**分层递进**的组织架构，从高层到低层逐步构建IR结构：

```
Module (模块层)
├── CompUnit (编译单元层)
│   ├── Global Declarations (全局声明层)
│   └── Function Definitions (函数定义层)
│       ├── Function Parameters (函数参数层)
│       └── Function Body (函数体层)
│           ├── Block (代码块层)
│           └── BlockItem (块项目层)
```

**核心设计原则**：
1. **自顶向下构建**：从Module开始，逐层向下构建IR结构
2. **作用域管理**：通过RAII模式自动管理不同层次的作用域
3. **类型安全**：每个层次都有严格的类型检查和转换
4. **错误恢复**：完善的异常处理机制

#### 2.1.2 模块初始化
```cpp
std::any SysYIRGenerator::visitModule(SysYParser::ModuleContext *ctx)
{
    auto pModule = new Module();
    assert(pModule);
    module.reset(pModule);
    visitCompUnit(ctx->compUnit());
    return pModule;
}
```

#### 2.1.3 编译单元处理
编译单元处理遵循"先全局后函数"的原则：
1. 进入全局作用域
2. 注册预定义函数（如starttime、stoptime）
3. 处理全局声明（变量和常量）
4. 处理函数定义

#### 2.1.4 函数定义生成
函数定义生成包括以下步骤：
1. 创建函数对象并设置类型
2. 创建入口基本块
3. 处理函数参数（包括数组参数的特殊处理）
4. 生成函数体IR
5. 自动添加返回语句（如果需要）

#### 2.1.5 核心功能模块

**A. 类型系统处理**
- `visitFuncType()`: 处理函数返回类型（void/int/float）
- `visitBType()`: 处理基本类型（int/float）
- `visitFuncFParams()`: 处理函数形参，支持数组参数退化
- `visitFuncRParams()`: 处理函数实参，支持类型转换

**B. 函数调用处理**
- `visitCall()`: 处理函数调用，包括：
  - 特殊函数重命名（starttime/stoptime → _sysy_starttime/_sysy_stoptime）
  - 参数类型检查和自动转换
  - 位置信息记录

**C. 类型转换系统**
- `tryAutoCast()`: 智能类型转换，支持：
  - 数值类型转换（int ↔ float）
  - 布尔类型转换（数值 ↔ bool）
  - 数组退化（多维数组 → 指针）
  - 常量折叠优化

**D. 代码块管理**
- `visitBlock()`: 处理代码块，包括：
  - 自动作用域管理
  - 终结符检查
  - 基本块连接
- `visitBlockItem()`: 分发处理声明和语句

**E. 调试和工具功能**
- `printUseRelations()`: 打印Value的使用关系，用于调试
- `getLocationInfo()`: 获取语法节点的位置信息
- `collectLocalVars()`: 收集局部变量信息

#### 2.1.6 关键设计模式

**1. 访问者模式（Visitor Pattern）**
```cpp
// 每个语法节点都有对应的visit方法
std::any visitModule(SysYParser::ModuleContext *ctx);
std::any visitCompUnit(SysYParser::CompUnitContext *ctx);
std::any visitFuncDef(SysYParser::FuncDefContext *ctx);
```

**2. RAII作用域管理**
```cpp
// 自动管理作用域生命周期
SymbolTable::GlobalScope scope(mTables);  // 全局作用域
SymbolTable::LocalScope scope(mTables);   // 函数作用域
SymbolTable::BlockScope scope(mTables);   // 块作用域
```

**3. 异常安全设计**
```cpp
try {
    // IR生成逻辑
} catch (const std::exception &e) {
    std::cerr << "CRASH in visitCompUnit: " << e.what() << "\n";
    throw; // 重新抛出以便外部捕获
}
```

**4. 类型安全转换**
```cpp
// 使用std::any进行类型安全的返回值传递
auto result = ctx->addExp()->accept(this);
if (result.type() == typeid(Value*)) {
    Value* exp = std::any_cast<Value*>(result);
    return exp;
}
```

#### 2.1.7 数据流控制

**自上而下的数据流**：
1. **Module层**：创建顶层模块结构
2. **CompUnit层**：管理全局声明和函数定义
3. **Function层**：处理函数参数和函数体
4. **Block层**：管理代码块和局部变量
5. **Statement层**：生成具体的IR指令

**作用域数据流**：
```
Global Scope → Local Scope → Block Scope
     ↓              ↓            ↓
Global Vars → Function Params → Local Vars
```

这种组织逻辑确保了：
- **模块化设计**：每个层次职责清晰
- **可维护性**：易于调试和扩展
- **类型安全**：严格的类型检查
- **性能优化**：合理的缓存和重用机制

### 2.2 声明处理模块（SysYDecl.cpp）

#### 2.2.1 声明分类处理
系统根据作用域自动区分全局声明和局部声明：
- **全局声明**: 生成GlobalValue，支持常量折叠
- **局部声明**: 生成AllocaInst，支持运行时初始化

#### 2.2.2 变量定义处理
`processVarDef`函数是变量定义的核心，支持：
- 基本类型解析（int/float）
- 数组维度计算
- 初始化值处理
- 类型转换和检查

#### 2.2.3 数组初始化
实现了复杂的多维数组初始化算法：
```cpp
std::any SysYIRGenerator::processArrayInit(
    SysYParser::InitValContext* ctx,
    Type* elemType,
    SysYIRGenerator* generator,
    const std::vector<size_t>& staticDims)
```

该算法使用深度优先搜索处理嵌套的初始化列表，支持：
- 部分初始化（未指定的元素自动填充零值）
- 多维数组的正确索引计算
- 类型安全的元素访问

### 2.3 语句处理模块（SysYStmt.cpp）

#### 2.3.1 控制流管理
实现了完整的控制流图构建：
- **条件分支**: 通过`pushTF`/`popTF`管理true/false目标
- **循环控制**: 通过`pushCondExit`/`popCondExit`管理break/continue目标
- **基本块连接**: 自动建立前驱后继关系

#### 2.3.2 If语句生成
If语句生成采用标准的三地址码模式：
1. 条件块：计算条件值并分支
2. Then块：处理true分支
3. Else块：处理false分支（如果存在）
4. Merge块：合并控制流

#### 2.3.3 While语句生成
While语句生成包括：
1. 条件块：计算循环条件
2. 循环体块：执行循环语句
3. 退出块：循环结束后的执行点
4. 自动优化：常量条件折叠

### 2.4 表达式处理模块（SysYExp.cpp）

#### 2.4.1 表达式分类
支持SysY语言的所有表达式类型：
- **算术表达式**: addExp、mulExp、unaryExp
- **关系表达式**: relExp、eqExp
- **逻辑表达式**: lAndExp、lOrExp
- **左值表达式**: lVal（支持数组访问）

#### 2.4.2 常量折叠优化
在全局作用域和编译时计算中实现常量折叠：
```cpp
if(lval->isConstant() && rval->isConstant()) {
    auto* lconst = dynamic_cast<ConstantValue*>(lval);
    auto* rconst = dynamic_cast<ConstantValue*>(rval);
    // 执行常量计算
    int result = isAdd ? (l + r) : (l - r);
    return ConstantValue::get(result);
}
```

#### 2.4.3 类型系统
实现了完整的类型转换系统：
- **自动类型提升**: int → float
- **指针解引用**: 自动处理指针类型
- **数组退化**: 多维数组到指针的自动转换
- **布尔类型处理**: 数值到布尔值的转换

## 3. 关键实现细节

### 3.1 符号表管理系统

#### 3.1.1 分层符号表设计
我们实现了完整的分层符号表系统，支持三种作用域：

```cpp
enum ScopeKind {
    Global,  // 全局作用域
    Local,   // 函数作用域
    Block    // 块作用域
};
```

#### 3.1.2 符号条目结构
每个符号条目包含完整的信息：
```cpp
struct SymbolEntry {
    sysy::Value* value;        // 实际的Value（对于数组是alloca指令）
    sysy::Type* originalType;  // 原始类型（对于数组是ArrayType）
    bool isFunctionParam;      // 是否为函数参数
};
```

#### 3.1.3 作用域管理
使用RAII模式自动管理作用域：
- **GlobalScope**: 全局作用域，存储全局变量和函数
- **LocalScope**: 函数作用域，存储函数参数和局部变量
- **BlockScope**: 块作用域，存储块级变量

```cpp
struct GlobalScope {
    SymbolTable& tables_ref;
    GlobalScope(SymbolTable& tables) : tables_ref(tables) {
        tables.enter(Global);
    }
    ~GlobalScope() {
        tables_ref.exit();
    }
};
```

#### 3.1.4 符号查找机制
实现了高效的符号查找算法：
- **深度优先查找**: 从内层作用域向外层查找
- **类型信息获取**: 支持获取符号的原始类型
- **特殊类型检查**: 数组、函数参数等特殊类型的识别

```cpp
const SymbolEntry* lookupEntry(const std::string& name) const {
    for (const auto& scope : symbols) {
        auto it = scope.second.find(name);
        if (it != scope.second.end())
            return &it->second;
    }
    return nullptr;
}
```

#### 3.1.5 唯一命名机制
为了解决变量名冲突问题，实现了智能的命名机制：
- **全局变量**: 保持原名
- **局部变量**: 添加计数器后缀
- **自动截断**: 限制名称长度以提高可读性

```cpp
std::string generateUniqueName(const std::string& originalName) {
    std::string baseName = originalName.substr(0, 10);
    if (isGlobalScope()) {
        return baseName;
    } else {
        return baseName + "." + std::to_string(varCounter++);
    }
}
```

#### 3.1.6 数组类型管理
专门处理数组类型的特殊需求：
- **维度信息保存**: 保存完整的数组维度信息
- **类型退化处理**: 处理数组到指针的自动转换
- **边界检查支持**: 为运行时边界检查提供类型信息

```cpp
bool isArray(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    return entry && entry->originalType && entry->originalType->isArray();
}

sysy::ArrayType* getArrayType(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    if (entry && entry->originalType && entry->originalType->isArray()) {
        return static_cast<sysy::ArrayType*>(entry->originalType);
    }
    return nullptr;
}
```

### 3.2 错误处理
实现了完善的错误处理机制：
- **语义错误**: 类型不匹配、未定义变量等
- **边界检查**: 数组访问越界检查
- **常量检查**: 全局作用域中的非常量表达式

### 3.3 性能优化
- **SSA形式**: 通过alloca指令实现SSA转换
- **死代码消除**: 自动跳过不可达的基本块
- **指令合并**: 常量表达式在编译时计算

### 3.4 调试支持
- **位置信息**: 保留源代码的行号和列号
- **调试输出**: 详细的IR生成过程日志
- **错误定位**: 精确的错误位置报告

## 4. 技术亮点

### 4.1 符号表创新设计
1. **分层架构**: 支持嵌套作用域，符合现代编程语言规范
2. **类型安全**: 完整的类型信息保存和检查
3. **内存管理**: 使用RAII模式，避免内存泄漏
4. **性能优化**: 哈希表实现，O(1)查找复杂度

### 4.2 数组处理优化
1. **多维支持**: 完整支持多维数组的声明和访问
2. **类型退化**: 正确处理数组到指针的自动转换
3. **边界检查**: 编译时和运行时的边界检查支持
4. **初始化优化**: 高效的数组初始化算法

### 4.3 控制流优化
1. **常量折叠**: 编译时计算常量表达式
2. **死代码消除**: 自动识别和跳过不可达代码
3. **基本块优化**: 智能的基本块合并和分割

## 5. 总结

我们的IR生成器成功实现了SysY语言到中间表示的完整转换，具有以下特点：

1. **完整性**: 支持SysY语言的所有语法特性
2. **正确性**: 严格的类型检查和语义验证
3. **效率**: 常量折叠和死代码消除等优化
4. **可维护性**: 模块化设计和清晰的代码结构
5. **可扩展性**: 易于添加新的语言特性

**符号表系统**作为IR生成器的核心基础设施，为整个编译过程提供了可靠的名字解析和类型管理支持，是系统稳定性和正确性的重要保障。

该IR生成器为后续的优化和代码生成阶段提供了坚实的基础。 