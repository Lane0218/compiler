1. 在本地

把client-windows.exe打开（记得关VPN)

2. 在云端

![image-20250730134009042](D:\Apps\Typora\images\image-20250730134009042.png)

* 打开ARM GDB
* 搜索端口

3. 在WSL里：

```
~/compiler-2025-spring/haha/sysy$ aarch64-linux-gnu-gcc -g -static -march=armv8-a \
  -I./sylib \
  -o 04_arr_defn3/04_arr_defn3 \
  04_arr_defn3/04_arr_defn3.s \
  ./sylib/sylib.c
~/compiler-2025-spring/haha/sysy$ gdb-multiarch 04_arr_defn3/04_arr_defn3

(gdb) target extended-remote 172.21.64.1:3333
#172.21.64.1是wsl ifconfig里的网址
(gdb)    remote put 04_arr_defn3/04_arr_defn3
/tmp/04_arr_defn3
(gdb) set remote exec-file /tmp/04_arr_defn3
(gdb) remote put testdata/functional/04_arr_defn3.in /tmp/71_full_conn.in
(gdb)  run  /bin/sh -c "/tmp/04_arr_defn3 < /tmp/04_arr_defn3.in"
```



