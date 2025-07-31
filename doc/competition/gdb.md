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
  -o 71_full_conn/71_full_conn \
  71_full_conn/71_full_conn.opt.s ./sylib/sylib.c
~/compiler-2025-spring/haha/sysy$ gdb-multiarch 71_full_conn/71_full_conn

(gdb) target extended-remote 172.21.64.1:3333
#172.21.64.1是wsl ifconfig里的网址
(gdb)    remote put 71_full_conn/71_full_conn /tmp/71_full_conn
(gdb) set remote exec-file /tmp/71_full_conn
(gdb) remote put testdata/functional/71_full_conn.in /tmp/71_full_conn.in
(gdb)  run  /bin/sh -c "/tmp/71_full_conn < /tmp/71_full_conn.in"
```



