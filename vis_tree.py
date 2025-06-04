from anytree import Node, RenderTree
import os
import sys

def parse_tree_structure(file_path):
    """
    解析树状结构文本文件，构建树结构
    """
    # 读取文件内容
    with open(file_path, 'r') as f:
        lines = f.readlines()
    
    # 初始化根节点和栈
    root = Node("Root", parent=None)
    stack = [(root, -1)]  # (节点, 层级)
    current_level = -1
    last_node = root
    
    for line in lines:
        # 跳过空行
        if not line.strip():
            continue
        
        # 计算缩进层级
        indent = len(line) - len(line.lstrip())
        
        # 处理根节点
        if indent == 0:
            name = line.strip()
            if name.startswith("./"):
                name = name[2:]  # 去除"./"前缀
            node = Node(name, parent=root)
            stack = [(node, 0)]
            last_node = node
            current_level = 0
            continue
        
        # 计算当前层级
        level = indent // 2  # 假设每级缩进2个空格
        
        # 提取节点名称
        name = line.strip()
        if "── " in name:
            name = name.split("── ", 1)[1]
        
        # 创建节点并设置父子关系
        if level > current_level:
            # 子节点
            node = Node(name, parent=last_node)
            stack.append((node, level))
        else:
            # 回溯到同级或上级
            while stack and stack[-1][1] >= level:
                stack.pop()
            if stack:
                parent_node = stack[-1][0]
                node = Node(name, parent=parent_node)
                stack.append((node, level))
        
        last_node = node
        current_level = level
    
    return root

def visualize_tree(root):
    """
    可视化树结构
    """
    print("目录结构可视化:")
    for pre, fill, node in RenderTree(root):
        print(f"{pre}{node.name}")

if __name__ == "__main__":
    file_path="./zjc_struct.txt"
    if not os.path.exists(file_path):
        print(f"文件不存在: {file_path}")
        sys.exit(1)
    
    root = parse_tree_structure(file_path)
    visualize_tree(root)
