---
type: "always_apply"
---

以下是完整的编译与测试流程，以便验证你修复的编译器bug是否已经解决：

注意：以下脚本均在项目根目录下运行

**编译步骤：**
```bash
./temp_file/shells/ljc_test.sh
```
这个脚本会重新编译整个编译器项目。

**测试运行步骤：**
```bash
./ljc_arm.sh ./testdata/functional/21_if_test2.sy
```
其中：
- `./ljc_arm.sh` 是测试脚本
- `./testdata/functional/21_if_test2.sy` 是测试用例的源程序路径

**输出说明：**
运行后会在项目根目录下生成一个以源程序名称命名的目录（即`21_if_test2/`），该目录包含：
- 生成的日志文件（.log）
- IR中间表示文件（.opt.ir）
- MIR机器中间表示文件（.opt.mir）  
- ARM汇编代码文件（.opt.s）
- 其他相关的编译产物

这些文件可以帮助你分析编译过程的每个阶段，验证我们的修复是否正确解决了bug。

请使用这个流程来测试修复效果。