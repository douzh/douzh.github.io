# -*- coding: utf-8 -*-
"""检查每个 md 的 H1 编号是否与文件名前缀一致。"""
import io
import os
import re

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

for dirpath, dirnames, filenames in os.walk(ROOT):
    dirnames[:] = [d for d in dirnames if not d.startswith(".")]
    for fn in sorted(filenames):
        if not fn.endswith(".md") or fn == "README.md":
            continue
        path = os.path.join(dirpath, fn)
        with io.open(path, encoding="utf-8") as f:
            first = f.readline().strip()
        m_file = re.match(r"(\d+)", fn)
        m_head = re.search(r"^#\s*(\d+)\s*[｜|]", first)
        rel = os.path.relpath(path, ROOT)
        if not m_file:
            print(f"[无编号] {rel}")
        elif not m_head:
            print(f"[标题无编号] {rel} -> {first}")
        elif m_file.group(1).zfill(2) != m_head.group(1).zfill(2):
            print(f"[不一致] {rel} 文件名 {m_file.group(1)} vs 标题 {m_head.group(1)}")
print("检查完成")
