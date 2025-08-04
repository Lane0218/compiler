```

 sudo lsof -i :1234
 sudo kill -9 22842
aarch64-linux-gnu-gcc -g -static -march=armv8-a     -I./sylib     -o 94_nested_loops/94_nested_loops 94_nested_loops/94_nested_loops.opt.s ./sylib/sylib.c

cat 94_nested_loops/94_nested_loops.in - | qemu-aarch64 -g 1234 94_nested_loops/94_nested_loops

gdb-multiarch 94_nested_loops/94_nested_loops

target remote localhost:1234

c

bt
```

