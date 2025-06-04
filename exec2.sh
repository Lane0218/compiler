#!/bin/bash
SOURCE_DIR="my_mid/my_s"
OUTPUT_DIR="my_mid/my_exe"
LOG_DIR="log/e_log"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")


for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    # 为每个子目录创建输出目录
    mkdir -p "$output_subdir"
    
    echo "处理目录: $source_subdir → $output_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.s" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        output_filename="${filename%.s}.exe"
        output_file="$output_subdir/$output_filename"

        log_filename="${filename%.s}.log"
        log_file="$log_subdir/$log_filename"
        
        gcc -no-pie "$source_file" -o "$output_file" 1>/dev/null 2>"$log_file"
        
        echo "  已转换: $source_file → $output_file"
    done
done

echo "操作完成! 所有.s文件已转换为可执行文件并输出到 $OUTPUT_DIR 目录"
