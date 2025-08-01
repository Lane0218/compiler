```
aarch64-linux-gnu-gcc -g -static -march=armv8-a     -I./sylib     -o 62_percolation/62_percolation 62_percolation/62_percolation.opt.s ./sylib/sylib.c

cat 62_percolation/62_percolation.in - | qemu-aarch64 -g 1234 62_percolation/62_percolation

gdb-multiarch 62_percolation/62_percolation

target remote localhost:1234

c

bt
```

