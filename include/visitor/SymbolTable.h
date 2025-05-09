#pragma once

#include "ir/IR.h"
#include <cassert>
#include <memory>
#include <forward_list>
#include <unordered_map>

namespace sysy {

class SymbolTable {
  // 符号表的作用域
  enum ScopeKind{
    Global,
    Local,
    Block,
  };
public:
/** 全局符号表（Global Symbol Table）
 * 位置：Module 级别
 * 存储内容：全局变量、函数、别名等
 * 一个 Module 代表一个编译单元（例如一个 C/C++ 源文件编译后的 IR）。
 * Module 维护了一个符号表来管理全局作用域的符号
 */
struct GlobalScope {
  SymbolTable& tables_ref;
  GlobalScope(SymbolTable& tables) : tables_ref(tables) {
    tables.enter(Global);
  }
  ~GlobalScope() {
    tables_ref.exit();
  }
};
/** 局部符号表（Local Symbol Table）
 * 位置：Function、BasicBlock 级别
 * 存储内容：函数参数、局部变量、临时值
 *
 * LLVM 采用 ValueSymbolTable 来存储局部符号。Function 维护了一个 ValueSymbolTable，其中包含：
 *
 * 参数（Arguments）
 * 基本块（Basic Blocks）
 * 指令（Instructions）
 */
struct LocalScope {
  SymbolTable& tables_ref;
  LocalScope(SymbolTable& tables) : tables_ref(tables) {
    tables.enter(Local);
  }
  ~LocalScope() {
    tables_ref.exit();
  }


};  

struct BlockScope {
  SymbolTable& tables_ref;
  BlockScope(SymbolTable& tables) : tables_ref(tables) {
    tables.enter(Block);
  }
  ~BlockScope() {
    tables_ref.exit();
  }
};

private:
  /** 符号表的实现
   * 使用 std::forward_list 来存储符号表的作用域和符号表内容
   * 每个作用域使用 std::unordered_map 来存储符号名和对应的 Value* 指针
   * 符号表的结构如下：
   * std::forward_list<std::pair<ScopeKind, std::unordered_map<std::string, Value*>>>
   * 其中，ScopeKind 表示符号表的作用域类型，std::unordered_map<std::string, Value*> 表示符号表的内容
   */
  std::forward_list<std::pair<ScopeKind, std::unordered_map<std::string, sysy::Value*>>> symbols; 
public:
  SymbolTable() = default;
  /** 判断当前符号表处于 Global 作用域 还是 Local 作用域 */
  bool isGlobalScope() const {
    return symbols.front().first == Global;
  }
  bool isLocalScope() const {
    return symbols.front().first == Local;
  }
  bool isBlockScope() const {
    return symbols.front().first == Block;
  }
  /** 为当前作用域插入符号 */
  void insert(const std::string& name, sysy::Value* value) {
    assert(not symbols.empty());
    symbols.front().second[name] = value;
  }
  /** 在当前作用域查找符号 */
  sysy::Value* lookup(const std::string& name) const {
    for (const auto& scope : symbols) {
      auto it = scope.second.find(name);
      if (it != scope.second.end())
        return it->second;
    }
    return nullptr;
  }

private:
  void enter(ScopeKind kind) {
    symbols.emplace_front();
    symbols.front().first = kind;
  }
  void exit() {
    symbols.pop_front();
  }
  
  
};

} // namespace sysy