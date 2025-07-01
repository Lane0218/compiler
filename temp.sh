echo "开始检查..."
cd temp_file/my_mid/my_exe
cnt=0
find . -type f -name "*.exe" | while read exe; do
    name=$(basename "$exe" .exe)
    found=$(find ../../log/r_log -name "$name.rlog" | wc -l)
    if [ $found -eq 0 ]; then
        echo "$exe 没有生成 rlog"
        cnt=$((cnt+1))
    fi
done
echo "检查结束。没有生成rlog的exe有cnt=$cnt"