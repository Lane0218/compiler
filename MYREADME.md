## 解决antlr编译报错问题
```bash
cd antlr/antlr4-runtime-4.13.2/
cmake -S . -B build -DANTLR_JAR_LOCATION=$(realpath ../antlr-4.13.2-complete.jar) -DWITH_DEMO=True
cmake --build build -j4
cp antlr/antlr4-runtime-4.13.2/dist/libantlr4-runtime.a antlr/antlr4-runtime-4.13.2/runtime/libantlr4-runtime.a
```