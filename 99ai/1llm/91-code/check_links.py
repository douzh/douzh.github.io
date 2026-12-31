# -*- coding: utf-8 -*-
"""扫描 1llm 下所有 md，检查正文里出现的 *.md 引用是否指向真实文件。

用法：python check_links.py
输出：每条断链一行，最后给汇总。
"""
import io
import os
import re

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
PAT = re.compile(r"([\w\-./ ]{0,60}?[\u4e00-\u9fa5\w\-：]+\.md)")

broken = []
total = 0

for dirpath, dirnames, filenames in os.walk(ROOT):
    dirnames[:] = [d for d in dirnames if not d.startswith(".")]
    for fn in filenames:
        if not fn.endswith(".md"):
            continue
        path = os.path.join(dirpath, fn)
        with io.open(path, encoding="utf-8") as f:
            text = f.read()
        for lineno, line in enumerate(text.splitlines(), 1):
            # 去掉代码块里的内容不做判断（简单跳过以 ``` 或 |  开头的图片行也行，这里全查）
            for m in PAT.finditer(line):
                ref = m.group(1).strip()
                if ref.startswith("http"):
                    continue
                total += 1
                # 只取路径里的文件名部分，允许 ../ 前缀
                if ref.startswith("../") or ref.startswith("./"):
                    target = os.path.normpath(os.path.join(dirpath, ref))
                else:
                    target = os.path.join(dirpath, ref)
                if not os.path.exists(target):
                    broken.append((os.path.relpath(path, ROOT), lineno, ref))

print(f"共检查 md 引用 {total} 处，断链 {len(broken)} 处")
for rel, lineno, ref in broken:
    print(f"  {rel}:{lineno}  ->  {ref}")
