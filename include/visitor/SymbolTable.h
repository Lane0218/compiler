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
    bool isFunctionParam;      // 是否为函数参数
    
    SymbolEntry() : value(nullptr), originalType(nullptr), isFunctionParam(false) {}
    SymbolEntry(sysy::Value* val, sysy::Type* type, bool isParam = false) 
        : value(val), originalType(type), isFunctionParam(isParam) {}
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
  
  /** 变量计数器，用于生成唯一的LLVM变量名 */
  static int varCounter;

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

  std::string generateUniqueName(const std::string& originalName) {
    std::string baseName = originalName.substr(0, 10);  // 截取前10个字符
    if (isGlobalScope()) {
      // 全局变量
      return baseName;
    } else {
      return baseName + "." + std::to_string(varCounter++);
    }
  }

  /** 为当前作用域插入符号 */
  /** 统一的插入方法 */
  void insert(const std::string& name, sysy::Value* value, 
            sysy::Type* originalType = nullptr, bool isParam = false) {
    assert(not symbols.empty());
    
    std::string uniqueName = generateUniqueName(name);
    value->setName(uniqueName);
    
    // 如果没有指定原始类型，使用Value自身的类型
    sysy::Type* type = originalType ? originalType : value->getType();
    symbols.front().second[name] = SymbolEntry(value, type, isParam);
  }


  void insertWithUniqueName(const std::string& Uniquename, sysy::Value* value,
  sysy::Type* originalType = nullptr, bool isParam = false) {
    assert(not symbols.empty());
    sysy::Type* type = originalType ? originalType : value->getType();
    symbols.front().second[Uniquename] = SymbolEntry(value, type, isParam);
  }


  /** 查找符号 - 多个版本 */
  
  std::string getUniqueName(const std::string& name) const {
      const auto* entry = lookupEntry(name);
      if (entry && entry->value) {
          return entry->value->getName();
      }
      return "";  // 符号不存在
  }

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
  

  // 新增：检查是否为函数参数
  bool isFunctionParam(const std::string& name) const {
    const auto* entry = lookupEntry(name);
    return entry && entry->isFunctionParam;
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


private:
  void enter(ScopeKind kind) {
    symbols.emplace_front();
    symbols.front().first = kind;
  }
  void exit() {
    symbols.pop_front();
  }
};

// 静态成员声明
inline int SymbolTable::varCounter = 0;

}