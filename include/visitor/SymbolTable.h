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

  // 符号条目结构，存储符号的完整信息
  struct SymbolEntry {
    sysy::Value* value;        // 实际的 Value（对于数组是 alloca 指令）
    sysy::Type* originalType;  // 原始类型（对于数组是 ArrayType）
   
    SymbolEntry() : value(nullptr), originalType(nullptr) {}
    
    SymbolEntry(sysy::Value* val, sysy::Type* type) 
        : value(val), originalType(type) {}
  };

public:
  /** 全局符号表（Global Symbol Table） */
  struct GlobalScope {
    SymbolTable& tables_ref;
    GlobalScope(SymbolTable& tables) : tables_ref(tables) {
      tables.enter(Global);
    }
    ~GlobalScope() {
      tables_ref.exit();
    }
  };

  /** 局部符号表（Local Symbol Table） */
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
  /** 符号表的实现 */
  std::forward_list<std::pair<ScopeKind, std::unordered_map<std::string, SymbolEntry>>> symbols; 

public:
  SymbolTable() = default;

  /** 判断当前符号表处于什么作用域 */
  bool isGlobalScope() const {
    return !symbols.empty() && symbols.front().first == Global;
  }
  bool isLocalScope() const {
    return !symbols.empty() && symbols.front().first == Local;
  }
  bool isBlockScope() const {
    return !symbols.empty() && symbols.front().first == Block;
  }

  /** 为当前作用域插入符号 */
  
  // 原有的简单插入方法（向后兼容）
  void insert(const std::string& name, sysy::Value* value) {
    assert(not symbols.empty());
    symbols.front().second[name] = SymbolEntry(value, value->getType());
  }
  
  // 新的插入方法，支持指定原始类型
  void insert(const std::string& name, sysy::Value* value, sysy::Type* originalType) {
    assert(not symbols.empty());
    symbols.front().second[name] = SymbolEntry(value, originalType);
  }
  
  // 专门用于插入数组的方法（为了语义清晰）
  void insertArray(const std::string& name, sysy::Value* allocaInst, sysy::Type* arrayType) {
    insert(name, allocaInst, arrayType);
  }
  
  // 专门用于插入函数的方法（为了语义清晰）
  void insertFunction(const std::string& name, sysy::Value* function, sysy::Type* functionType) {
    insert(name, function, functionType);
  }

  /** 查找符号 - 多个版本 */
  
  // 原有的查找方法（向后兼容）
  sysy::Value* lookup(const std::string& name) const {
    for (const auto& scope : symbols) {
      auto it = scope.second.find(name);
      if (it != scope.second.end())
        return it->second.value;
    }
    return nullptr;
  }
  
  // 查找符号条目（获取完整信息）
  const SymbolEntry* lookupEntry(const std::string& name) const {
    for (const auto& scope : symbols) {
      auto it = scope.second.find(name);
      if (it != scope.second.end())
        return &it->second;
    }
    return nullptr;
  }
  
  // 获取符号的原始类型
  sysy::Type* getOriginalType(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    return entry ? entry->originalType : nullptr;
  }
  
  // 检查是否为数组（通过类型判断）
  bool isArray(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    return entry && entry->originalType && entry->originalType->isArray();
  }
  
  // 检查是否为函数（通过类型判断）
  bool isFunction(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    return entry && entry->originalType && entry->originalType->isFunction();
  }
  
  // 获取数组类型（如果是数组的话）
  sysy::ArrayType* getArrayType(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    if (entry && entry->originalType && entry->originalType->isArray()) {
      return static_cast<sysy::ArrayType*>(entry->originalType);
    }
    return nullptr;
  }

  // 获取函数类型（如果是函数的话）
  sysy::FunctionType* getFunctionType(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    if (entry && entry->originalType && entry->originalType->isFunction()) {
      return static_cast<sysy::FunctionType*>(entry->originalType);
    }
    return nullptr;
  }

  // 获取符号的 Value 和原始类型
  std::pair<sysy::Value*, sysy::Type*> lookupWithType(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    if (entry) {
      return {entry->value, entry->originalType};
    }
    return {nullptr, nullptr};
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

} // namespace sysy （（是不是要给符号表加个逻辑