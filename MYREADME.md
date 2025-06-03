# SysY 编译器使用说明

## 📖 概述

SysY 编译器是一个支持 SysY 语言的编译器，能够将 SysY 源代码编译为 ARM 汇编代码。编译器支持多种输出格式和调试选项。

## ⚠️解决antlr编译报错问题
```bash
cd antlr/antlr4-runtime-4.13.2/
cmake -S . -B build -DANTLR_JAR_LOCATION=$(realpath ../antlr-4.13.2-complete.jar) -DWITH_DEMO=True
cmake --build build -j4
cp dist/libantlr4-runtime.a runtime/libantlr4-runtime.a
cd ..
cd ..
rm -rf build/
cmake -S . -B build
cmake --build build -j8
./build/bin/compiler -s ir ./classtest/test/01_add.sy
```

## 🚀 基本用法

```bash
compiler [options] inputfile
```

## 📋 命令行选项

### 基本选项

| 选项 | 长选项 | 参数 | 描述 |
|------|--------|------|------|
| `-h` | `--help` | 无 | 显示帮助信息并退出 |
| `-f` | 无 | 无 | 格式化输入文件（美化输出） |
| `-o` | 无 | `<file>` | 指定输出文件（默认：标准输出） |

### 编译阶段控制

| 选项 | 长选项 | 参数 | 描述 |
|------|--------|------|------|
| `-s` | 无 | `{ast,ir,mir,asm}` | 在指定阶段后停止编译 |
| 无 | `--emit-ir` | 无 | 输出 IR 中间表示 |
| 无 | `--emit-mir` | 无 | 输出 MIR 机器中间表示 |

### 调试选项

| 选项 | 参数 | 描述 |
|------|------|------|
| `-d` | 无 | 启用调试输出 |
| `-v` | 无 | 启用详细调试输出 |
| `-l` | `<file>` | 将调试信息记录到指定文件 |

## 💡 使用示例

### 基本编译
```bash
# 编译为汇编代码
compiler main.sy

# 编译并输出到文件
compiler main.sy -o main.s
```

### 查看中间表示
```bash
# 查看抽象语法树
compiler main.sy -s ast

# 查看 IR 中间表示
compiler main.sy --emit-ir
compiler main.sy -s ir

# 查看 MIR 机器中间表示
compiler main.sy --emit-mir
compiler main.sy -s mir
```

### 调试模式
```bash
# 启用基本调试信息
compiler main.sy -d

# 启用详细调试信息
compiler main.sy -v

# 调试信息保存到文件
compiler main.sy -d -l debug.log

# 生成 MIR 并启用调试
compiler main.sy --emit-mir -v -l mir_debug.log
```

### 组合使用
```bash
# 生成 IR 并保存到文件，同时记录调试信息
compiler main.sy --emit-ir -o main.ir -d -l compile.log

# 详细调试模式下生成汇编代码
compiler main.sy -v -o main.s
```