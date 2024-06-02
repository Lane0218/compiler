# SysY Compiler

用于实现SysY编译器的代码框架。

## Getting Started

建议使用Ubuntu 22.04系统，原生版本与WSL版本均可。

[Ubuntu下载与安装说明](https://ubuntu.com/download/desktop)

[WSL Ubuntu安装说明](https://learn.microsoft.com/en-us/windows/wsl/install)

SysY编译器前端基于[ANTLR](https://www.antlr.org/index.html)工具实现，本仓库已经包含ANTLR 4.12.0版本的可执行程序与C++运行时库，但编译ANTLR运行时库存在一些依赖，需要提前安装。

```bash
sudo apt update
sudo apt install -y uuid-dev libutfcpp-dev pkg-config make git cmake openjdk-11-jre
```

依赖安装完成后，可以开始构建SysY编译器（构建过程包含了ANTLR运行时库的构建）。

```bash
git clone https://gitee.com/xsu1989/sysy.git
cd sysy
cmake -S . -B build
cmake --build build
```

构建完成后，可以运行一个小的测试用例。该测试将逗号分隔的整数或字符串列表进行格式化后重新输出，即将相邻参数之间的分隔统一调整为逗号外加一个空格。

```bash
cat /test/funcrparams.sysy
# -> 1,0xa ,  011,	"hellow"
./build/bin/sysyc -f test/funcrparams.sy
# -> 1, 0xa, 011, "hellow"
```

## 参考资料

所有资料均存放于`doc`目录

[ANTLR手册](doc/The%20Definitive%20ANTLR%204%20Reference.pdf)

[SysY语言规范](doc/sysy-2022-spec.pdf)

[SysY运行时库](doc/sysy-2022-runtime.pdf)

[ARM相关资料](doc/arm/)

[RISC-V相关资料](doc/riscv/)

## 实验1：用ANTLR实现SysY词法/语法分析器  

当前的代码框架已经部署好了编译环境，同学们可专注于程序开发。

在实验1中，同学们需要完成的任务包括

- 参照SysY语言规范，修改`src/SysY.g4`文件，实现SysY词法/语法的完整定义
- （进阶内容）SysY格式化器。修改`src/ASTPrinter.h`与`src/ASTPrinter.cpp`，实现从AST输出源程序，但输出的源程序是经过格式化的，测试用例为`test/format-test.sy`，格式化后的参考结果为`test/format-ref.sy`

修改代码后只需要执行`cmake --build build`命令重新构建项目，ANTLR工具会从`SysY.g4`生成词法/语法分析器，生成的文件位于`./build/src`目录。

```bash
$ ls build/src/
CMakeFiles           SysYBaseVisitor.cpp  SysY.interp    SysYLexer.h       SysYLexer.tokens  SysYParser.h  SysYVisitor.cpp
cmake_install.cmake  SysYBaseVisitor.h    SysYLexer.cpp  SysYLexer.interp  SysYParser.cpp    SysY.tokens   SysYVisitor.h
```

完成实验1后，可以通过执行`sysyc`观察生成的IR。

```bash  
./build/sysyc -s ast test/funcrparams.sy
```

完成格式化器进阶内容后，可以通过执行`sysyc`观察格式化器的执行效果。

```bash  
./build/sysyc -f test/format-test.sy
```

## 实验2：从AST生成中间表示

代码框架提供的基础设施包括

- IR相关数据结构的定义：`src/IR.h`
- 创建IR对象的工具类`src/IRBuilder.h`
- IR生成器的示例代码`src/SysYIRGenerator.h`

在实验2中，同学们需要完成的任务包括

- 熟悉掌握IR定义与相关数据结构
- 向`src/SysYIRGenerator.h`、`src/SysYIRGenerator.cpp`中增加相关代码，从AST生成IR（基于visitor机制）。

完成实验2后，可以通过执行`sysyc`观察生成的IR。

```bash  
./build/sysyc -s ir 01_add.sy
```

请同学们仔细阅读代码学习IR的定义。可以使用doxygen工具自动生成HTML文档

```bash
sudo apt install doxygen graphviz
doxygen doc/Doxyfile
```

上述命令执行完毕后，将在doxygen/html下找到生成的代码文档。

## 实验3：从SysY IR 生成ARMv7汇编代码

### 后端相关源码

当前ref2分支为ARMv7后端代码实验,已经包含了后端代码生成的代码框架,包含

- 后端生成代码头文件`src/Backend.h`
- 后端生成代码源文件`src/Backend.cpp`  

本实验需要基于以上两个源文件添加ARMv7后端生成代码,完成这两个源文件中所有空函数的实现.
也可以按照自己的设计重头编写整个后端生成代码,不局限于本实验提供的后端代码框架,自由设计自己的ARMv7后端实现.

### 后端代码的编译与运行

在`src/sysyc.cpp`中调用了后端生成的最顶层函数接口`code_gen()`，该函数会逐层调用各层级的代码生成函数并最终生成ARMv7汇编代码并打印至屏幕。

通过下列命令运行编译产生的sysyc 

```bash  
./build/sysyc 01_add.sy
```

或者通过下列命令只生成SysY IR代码

```bash  
./build/sysyc 01_add.sy ir
```

### 测试  

本实验提供了2个sysy源文件用于调测试,分别是 test/01_add.sy (基础) 和 test/11_add2.sy (带函数调用); 当完成sysyc的编译器后端后,可以通过test下的Makefile文件编译生成测试程序的可
执行二进制.

#### 在x86平台编译运行测试代码

##### 下载并配置ARMv7交叉编译器工具链

在[Arm GNU Toolchain](https://developer.arm.com/downloads/-/arm-gnu-toolchain-downloads)下载安装交叉编译工具链,并设置环境变量PATH来使用交叉编译工具链

```bash  
export PATH=${your_arm-gnu-toolchain_path}/bin:$PATH;  
```

##### 安装qemu模拟器

```bash 
sudo apt update
sudo apt install qemu-system-arm qemu-user
```

##### 编译测试程序

使用如下命令调用完成后端实现的sysyc生成ARMv7汇编代码,并调用ARMv7交叉编译工具链汇编并链接生成可执行文件.

```bash 
cd test
../build/bin/sysyc 01_add.sy > 01_add.s
arm-none-linux-gnueabihf-gcc 01_add.s -o 01_add.out -static #注意使用-static选项来静态链接  
```

##### 使用qemu-arm模拟运行测试程序

```bash  
cd test
qemu-arm ./01_add.out
echo $? #查看测试程序返回值
```

##### 使用makefile编译与运行

```bash
cd test
make all -r #利用sysyc编译两个测试程序
make run -r #使用qemu-arm模拟运行两个测试程序
```

#### 在树莓派上编译运行测试代码

参见'Raspberry.pdf'设置树莓派的编译运行环境,也可以在自己的x86电脑上利用ARMv7交叉编译工具链来编译测试程序, 将编译产生的可执行文件上传到树莓派上运行.

### 交叉编译器生成汇编代码

可以通过如下的命令让交叉编译器生成汇编代码,以参考gcc后端的编译行为.  

```bash  
cd test  
cp 01_add.sy 01_add.c # 修改代码后缀名  
arm-none-linux-gnueabihf-gcc 01_add.c  -O0 -S  -o 01_add.S #O0编译优化  
```  

请自己构造一些简单的c程序,阅读交叉编译器编译产生的汇编代码来理解ARMv7汇编代码与编译器后端行为.  

### 实验考核

实验考核使用的sysy程序是 test/10_test.sy，考核时需要展示完整测试过程，包括(1)调用实现了后端代码生成功能的sysyc生成汇编代码，(2)经过汇编链接生成二进制可执行文件，(3)在Qemu或
树莓派平台上运行结果正确

### 参考文档

参见doc/backend/下的ARMv7相关文档

## 实验4：标量优化

### 实验任务

在前三次实验打通编译器前端-中端-后端基本功能的基础上，在编译中端增加标量优化支持

- 优化一: 循环优化，在控制流图中找出循环，完成循环不变量外提和强度削弱 (选作)
- 优化二：冗余删除，在公用子表达式删除、死代码删除、值编号、常数折叠和常数传播四种冗余优化中，选择完成至少一种优化。
- 进阶内容：在中端增加遍管理器支持

### 实验目标

通过实验，掌握到达定值分析、活跃变量分析、可用表达式分析等数据流分析方法，能够利用数据流分析和公用子表达式删除、死代码删除、值编号、常数折叠和常数传播等冗余优化算法实现相应的代码优化。

### 实验方法与主要步骤

1. 在编译中端增加到达定值分析、活跃变量分析、可用表达式分析等数据流分析遍
2. 实现所选循环优化和冗余删除任务种对应的优化算法，实现为对应的优化遍
3. 进阶内容：在中端增加遍管理器，管理实现的多个分析遍和优化遍，以更灵活的方式配置编译遍顺序

### 测试与验证

测试源程序为test/20_test_licm_sr.sy，test/21_test_cse.sy，test/22_test_dce.sy，test/23_test_vn.sy，test/24_test_cp_cf.sy，经过实验四生成的sysyc编译器能够

1. 生成经过循环优化或冗余删除优化后的汇编代码，交叉编译后的二进制文件可以在Qemu模拟器/树莓派上正确运行；
2. 对比查看优化前和优化后的IR，是否达到了要实现的优化目标。

## 实验5：寄存器分配

### 实验任务

在编译后端增加寄存器分配支持，选择一种分配方法实现寄存器分配

- 使用计数寄存器分配方法
- 进阶内容：图着色寄存器分配方法或线性扫描寄存器分配方法

### 实验目标

通过实验理解和掌握编译后端的寄存器分配方法，理解不同寄存器分配方法的优缺点

### 实验方法与主要步骤

1. 将ARMv7的R0-R10, R12作为可用寄存器资源
2. 遍历所有Function, 在每个Function内部，做寄存器分配
3. 维护RegTable符号表，记录哪些LocalValue分配到寄存器，以及具体寄存器编号
4. 维护StackTable符号表，记录哪些LocalValue分配到栈上，以及栈上的位置

### 测试与验证

测试源程序为test/30_test_reg_alloc.sy，验证经过实验五生成的sysyc编译器，能够生成完成了寄存器分配的的汇编代码，交叉编译后的二进制文件可以在Qemu模拟器/树莓派上正确运行。

1. 功能验证：能够生成完成了寄存器分配的的汇编代码，交叉编译后的二进制文件可以在Qemu模拟器/树莓派上运行且结果正确；
2. 性能验证：经寄存器分配后的代码在树莓派上的运行时间有效缩短。
