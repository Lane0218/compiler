#!/bin/bash
SOURCE_DIR="log/r_log"
OUTPUT_DIR="testdata"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")

timestamp=$(date +"%Y%m%d_%H%M%S")
log_filename="data_${timestamp}.log"

# 确保输出目录存在
mkdir -p "$OUTPUT_DIR"

tmpfile=$(mktemp) 
total_n=198

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    
    echo "[chdir]处理目录: $source_subdir → $output_subdir" >> "./testLOG/$log_filename"
    find "$source_subdir" -maxdepth 1 -type f -name "*.rlog" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        # 替换后缀名: .rlog → .flog
        output_filename="${filename%.rlog}.out"
        output_file="$output_subdir/$output_filename"
        
        if cmp -s "$source_file" "$output_file"; then
            echo "$filename：执行结果相同" >> "./testLOG/$log_filename"
            echo "1" >> "$tmpfile" 
        else
            echo "$filename：执行结果不同" >> "./testLOG/$log_filename"
        fi
    done
done

total=$(wc -l < "$tmpfile")
rm "$tmpfile"  # 删除临时文件

echo "执行正确比例：$total/$total_n" >> "./testLOG/$log_filename"
cat "./testLOG/$log_filename"