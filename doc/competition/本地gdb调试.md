```
aarch64-linux-gnu-gcc -g -static -march=armv8-a     -I./sylib     -o 87_many_params/87_many_params 87_many_params/87_many_params.opt.s ./sylib/sylib.c

cat 87_many_params/87_many_params.in - | qemu-aarch64 -g 1234 87_many_params/87_many_params

gdb-multiarch 87_many_params/87_many_params

target remote localhost:1234

c

bt
```

