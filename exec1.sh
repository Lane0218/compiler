#!/bin/bash
SOURCE_DIR="my_mid/whole_ir"
OUTPUT_DIR="my_mid/my_s"
LOG_DIR="log/s_log"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")

# 设置颜色
RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m' # No Color

# 确保所有必要的目录存在
mkdir -p "$OUTPUT_DIR"
mkdir -p "$LOG_DIR"

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    # 为每个子目录创建输出目录和日志目录
    mkdir -p "$output_subdir"
    mkdir -p "$log_subdir"
    
    echo "处理目录: $source_subdir → $output_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.ir" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        # 替换后缀名: .ir → .s
        output_filename="${filename%.ir}.s"
        output_file="$output_subdir/$output_filename"

        log_filename="${filename%.ir}.log"
        log_file="$log_subdir/$log_filename"
        
        # 运行 llc 命令并检查结果
        if llc -march=x86-64 "$source_file" -o "$output_file" 1>/dev/null 2>"$log_file"; then
            # 测试通过，删除日志文件
            rm -f "$log_file"
            echo -e "${GREEN}  已转换: $source_file → $output_file${NC}"
        else
            # 测试失败，保留日志文件并输出错误信息
            echo -e "${RED}  错误: 转换失败: $source_file${NC}"
            echo -e "${RED}  查看日志: $log_file${NC}"
        fi
    done
done

echo "操作完成! 所有.ir文件已转换为.s文件并输出到 $OUTPUT_DIR 目录"
