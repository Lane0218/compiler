# 这是老师仓库里的测试文件

调试方法：
# 1. 测试 IR 是否能运行（如果不依赖外部函数）
lli stencil0.ir

# 2. 生成汇编代码
llc stencil0.ir -o stencil0.s

# 3. 编译为可执行文件，带调试信息
gcc -g stencil0.s -o stencil0 -no-pie

# 4. 增加栈大小（根据需要）
ulimit -s 65536
./stencil0

# 5. 调试
gdb ./stencil0

# 6. 在 gdb 中运行输入文件
run < stencil0.in

# 7. 查看变量
p array

# 8. 查看汇编代码
cat stencil0.s

//很坏的消息，需要思考怎么改。
明白了！这是编译器IR生成的问题，不是源代码逻辑错误。`cutout`函数被调用131072次，但编译器生成的汇编代码每次调用都在栈上分配空间，导致栈溢出。

## 问题分析

从之前的汇编代码看，编译器为每个`cutout`调用都生成了：
```assembly
mov %rsp,%rcx          # 保存栈指针
lea -0x10(%rcx),%rsp   # 分配16字节栈空间
mov %edx,-0x10(%rcx)   # 存储参数
```

131072次调用 × 16字节 = 2MB+ 的栈空间，超出了限制。

## IR生成优化方案

### 1. 函数内联 (Function Inlining)

最直接的解决方案是将`cutout`函数内联：

```llvm
; 原来的IR可能是：
%result = call i32 @cutout(i32 %val)

; 优化后直接内联：
%cmp1 = icmp slt i32 %val, 0
%temp1 = select i1 %cmp1, i32 0, i32 %val
%cmp2 = icmp sgt i32 %temp1, 255  
%result = select i1 %cmp2, i32 255, i32 %temp1
```

### 2. 寄存器调用约定

修改函数调用约定，使用寄存器传参而不是栈：

```llvm
; 确保使用寄存器传参
define i32 @cutout(i32 %val) {
entry:
  %cmp1 = icmp slt i32 %val, 0
  br i1 %cmp1, label %ret_zero, label %check_upper

ret_zero:
  ret i32 0

check_upper:
  %cmp2 = icmp sgt i32 %val, 255
  br i1 %cmp2, label %ret_255, label %ret_val

ret_255:
  ret i32 255

ret_val:
  ret i32 %val
}
```

### 3. 编译器优化指令

在生成IR时添加优化属性：

```llvm
; 标记函数为内联候选
define internal i32 @cutout(i32 %val) alwaysinline {
  ; 函数体
}

; 或者标记为叶子函数(不调用其他函数)
define i32 @cutout(i32 %val) nounwind readnone {
  ; 函数体
}
```

### 4. 批量处理优化

如果你的编译器支持，可以生成向量化的IR：

```llvm
; 一次处理多个值
define <4 x i32> @cutout_vec(<4 x i32> %vals) {
  %zeros = splat <4 x i32> zeroinitializer
  %max_vals = splat <4 x i32> <i32 255, i32 255, i32 255, i32 255>
  
  %cmp1 = icmp slt <4 x i32> %vals, %zeros
  %temp = select <4 x i1> %cmp1, <4 x i32> %zeros, <4 x i32> %vals
  
  %cmp2 = icmp sgt <4 x i32> %temp, %max_vals
  %result = select <4 x i1> %cmp2, <4 x i32> %max_vals, <4 x i32> %temp
  
  ret <4 x i32> %result
}
```

## 编译器后端修改建议

### 1. 调用约定设置

确保小函数使用寄存器传参：
```cpp
// 在你的编译器中
if (function.isSmall() && function.getParamCount() <= 6) {
    function.setCallingConvention(CallingConv::Fast);
}
```

### 2. 强制内联小函数

```cpp
bool shouldInline(Function* func) {
    // cutout函数很小，强制内联
    if (func->getName() == "cutout" || 
        (func->getInstructionCount() < 10 && func->hasNoSideEffects())) {
        return true;
    }
    return false;
}
```

### 3. 栈分配优化

```cpp
// 避免为简单参数分配栈空间
if (isSimpleIntegerType(param.getType()) && 
    !param.isUsedAfterCall()) {
    // 直接使用寄存器，不分配栈空间
    useRegisterForParam(param);
}
```

## 临时解决方案

如果暂时无法修改IR生成逻辑，可以通过以下方式缓解：

### 1. 增加栈限制
```bash
ulimit -s unlimited  # 或者设置更大的值
```

### 2. 编译时优化
```bash
gcc -O2 -finline-functions -finline-small-functions source.c
```

### 3. 手动重写为宏
```c
#define CUTOUT(val) ((val) < 0 ? 0 : ((val) > 255 ? 255 : (val)))
```

## 根本解决

修改你的编译器，让它对于像`cutout`这样的简单函数：
1. **自动内联**
2. **使用寄存器传参**  
3. **避免不必要的栈分配**

这样就能避免栈溢出问题，同时提高性能。你使用的是什么编译器框架？LLVM还是自己实现的？我可以提供更具体的修改建议。
