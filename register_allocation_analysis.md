# 图着色寄存器分配中的控制流分析与数据流分析

## 概述

这个编译器在图着色寄存器分配中确实实现了**控制流分析**和**数据流分析**。以下是详细的分析结果。

## 控制流分析 (Control Flow Analysis)

### 1. IR级别的控制流图构建

在IR层面，`BasicBlock`类维护了完整的控制流图结构：

```cpp
class BasicBlock : public Value {
  // ...
  block_list successors;         ///< 前驱列表
  block_list predecessors;       ///< 后继列表
  
  void addSuccessor(BasicBlock *block);
  void addPredecessor(BasicBlock *block);
  static void conectBlocks(BasicBlock *prev, BasicBlock *next);
```

### 2. 机器级别的控制流图构建

在指令选择阶段，控制流关系被传递到机器级别：

```cpp
// 链接MachineBasicBlock的前驱和后继
for (const auto& bb_ptr : F->getBasicBlocks()) {
    CurMBB = bb_map.at(bb_ptr.get());
    for (auto succ : bb_ptr->getSuccessors()) {
        CurMBB->successors.push_back(bb_map.at(succ));
    }
    for (auto pred : bb_ptr->getPredecessors()) {
        CurMBB->predecessors.push_back(bb_map.at(pred));
    }
}
```

### 3. 支配分析 (Dominance Analysis)

实现了经典的迭代支配者计算算法：

```cpp
void DominatorTree::computeDominators(Function *F) {
  // 经典的迭代算法计算支配者集合
  BasicBlock *entryBlock = F->getEntryBlock();
  
  bool changed = true;
  while (changed) {
    changed = false;
    for (const auto &bb_ptr : F->getBasicBlocks()) {
      // 计算每个基本块的支配者集合
      for (BasicBlock *pred : bb->getPredecessors()) {
        // 支配者 = 所有前驱的支配者的交集
      }
    }
  }
}
```

## 数据流分析 (Data Flow Analysis)

### 1. 活跃性分析的三阶段实现

#### 阶段1：计算每个基本块的Use/Def集合

```cpp
// === 阶段 1: 预计算每个基本块的 use 和 def 集合 ===
std::map<MachineBasicBlock*, LiveSet> block_uses;
std::map<MachineBasicBlock*, LiveSet> block_defs;
for (auto& mbb_ptr : MFunc->getBlocks()) {
    MachineBasicBlock* mbb = mbb_ptr.get();
    LiveSet uses, defs;
    for (auto& instr_ptr : mbb->getInstructions()) {
        LiveSet instr_use, instr_def;
        getInstrUseDef(instr_ptr.get(), instr_use, instr_def);
        // use[B] = use[B] U (instr_use - def[B])
        for (unsigned u : instr_use) {
            if (defs.find(u) == defs.end()) {
                uses.insert(u);
            }
        }
        // def[B] = def[B] U instr_def
        defs.insert(instr_def.begin(), instr_def.end());
    }
}
```

#### 阶段2：块级别的迭代数据流分析

```cpp
// === 阶段 2: 在"块"粒度上进行迭代数据流分析，直到收敛 ===
bool changed = true;
while (changed) {
    changed = false;
    // 以逆后序遍历基本块，可以加速收敛
    for (auto it = MFunc->getBlocks().rbegin(); it != MFunc->getBlocks().rend(); ++it) {
        // 2.1 计算 live_out[B] = U_{S in succ(B)} live_in[S]
        LiveSet new_live_out;
        for (auto succ : mbb->successors) {
            new_live_out.insert(block_live_in[succ].begin(), block_live_in[succ].end());
        }
        
        // 2.2 计算 live_in[B] = use[B] U (live_out[B] - def[B])
        LiveSet live_out_minus_def = new_live_out;
        for (unsigned d : block_defs[mbb.get()]) {
            live_out_minus_def.erase(d);
        }
        LiveSet new_live_in = block_uses[mbb.get()];
        new_live_in.insert(live_out_minus_def.begin(), live_out_minus_def.end());
    }
}
```

#### 阶段3：指令级别的活跃性计算

```cpp
// === 阶段 3: 进行一次指令粒度的遍历，填充最终的 live_in_map 和 live_out_map ===
for (auto& mbb_ptr : MFunc->getBlocks()) {
    MachineBasicBlock* mbb = mbb_ptr.get();
    LiveSet live_out = block_live_out[mbb]; // 从已收敛的块级 live_out 开始
    
    for (auto instr_it = mbb->getInstructions().rbegin(); instr_it != mbb->getInstructions().rend(); ++instr_it) {
        MachineInstr* instr = instr_it->get();
        live_out_map[instr] = live_out;
        
        LiveSet use, def;
        getInstrUseDef(instr, use, def);
        
        LiveSet live_in = use;
        LiveSet diff = live_out;
        for (auto vreg : def) {
            diff.erase(vreg);
        }
        live_in.insert(diff.begin(), diff.end());
        live_in_map[instr] = live_in;
        
        // 更新 live_out，为块内的上一条指令做准备
        live_out = live_in;
    }
}
```

### 2. Use-Def分析

精确计算每条指令的使用和定义的寄存器集合：

```cpp
void RISCv64RegAlloc::getInstrUseDef(MachineInstr* instr, LiveSet& use, LiveSet& def) {
    bool first_reg_is_def = true; // 默认情况下，指令的第一个寄存器操作数是定义 (def)
    auto opcode = instr->getOpcode();
    
    // 特殊处理PSEUDO_KEEPALIVE指令
    if (opcode == RVOpcodes::PSEUDO_KEEPALIVE) {
        for (auto& op : instr->getOperands()) {
            if (op->getKind() == MachineOperand::KIND_REG) {
                auto reg_op = static_cast<RegOperand*>(op.get());
                if (reg_op->isVirtual()) {
                    use.insert(reg_op->getVRegNum()); // 它的所有操作数都是 "use"
                }
            }
        }
        return;
    }
    // ... 其他指令的Use/Def分析
}
```

## 算法特点

### 控制流分析特点：
1. **双层CFG维护**：在IR和机器级别都维护了完整的控制流图
2. **支配分析**：实现了经典的迭代支配者计算算法
3. **支配边界计算**：用于SSA形式的优化

### 数据流分析特点：
1. **逆向数据流**：活跃性分析从程序出口向入口传播信息
2. **不动点迭代**：使用迭代算法直到收敛
3. **逆后序遍历**：加速收敛的优化策略
4. **三层次精度**：
   - 指令级Use/Def计算
   - 基本块级活跃性传播  
   - 指令级精确活跃性计算

## 在寄存器分配中的应用

这些分析结果被用于：

1. **干扰图构建**：基于活跃性分析结果构建寄存器干扰图
2. **图着色算法**：使用干扰图进行寄存器分配
3. **溢出处理**：当着色失败时进行寄存器溢出

整个实现遵循了标准的编译器数据流分析方法，为图着色寄存器分配提供了准确的活跃性信息基础。
