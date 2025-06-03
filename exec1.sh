#!/bin/bash
SOURCE_DIR="my_mid/whole_ir"
OUTPUT_DIR="my_mid/my_s"
LOG_DIR="log/s_log"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")

# 确保输出目录存在
mkdir -p "$OUTPUT_DIR"

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    # 为每个子目录创建输出目录
    mkdir -p "$output_subdir"
    
    echo "处理目录: $source_subdir → $output_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.ir" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        # 替换后缀名: .ir → .s
        output_filename="${filename%.ir}.s"
        output_file="$output_subdir/$output_filename"

        log_filename="${filename%.ir}.log"
        log_file="$log_subdir/$log_filename"
        
        llc -march=x86-64 "$source_file" -o "$output_file" 1>/dev/null 2>"$log_file"
        
        echo "  已转换: $source_file → $output_file"
    done
done

echo "操作完成! 所有.ir文件已转换为.s文件并输出到 $OUTPUT_DIR 目录"
