# 这是老师仓库里的测试文件

#加上IR优化
./build/bin/compiler -s opt-ir classtest/testdata/dead-code-elimination-1.sy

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
