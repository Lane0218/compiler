对于cmp_log
调试方法：
1.先用 lli执行：
lli 03_sort2.ir
2.用llvm获得.s文件：
llc 03_sort2.ir -o 03_sort2.s
3.再用gcc编译：
gcc -g 03_sort2.s -o 03_sort2 -no-pie

4.运行时栈大小增加：
ulimit -s unlimited
./03_sort2 < 03_sort2.in

5.用gdb运行：gdb ./03_sort2
6.需要输入的话就：run < 03_sort2.in
7.用p命令查看变量：p array










