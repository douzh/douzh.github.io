"""把知识库 Markdown 里的图引用从 .png 切到 .svg（同目录 PNG 全部保留作后备）。

只替换 assets 下真实存在同名 .svg 的引用，避免把别处的 png 误改。
用法：python switch_figure_format.py svg   /   python switch_figure_format.py png
"""

import io
import os
import re
import sys
import glob

ROOT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm"
ASSETS = os.path.join(ROOT, "assets")

target = (sys.argv[1] if len(sys.argv) > 1 else "svg").lower()
assert target in ("svg", "png"), "参数只能是 svg 或 png"

pat = re.compile(r'((?:\.\./|\./)?assets/([A-Za-z0-9_\-]+))\.(png|svg)')

changed = []
for md in sorted(glob.glob(os.path.join(ROOT, "**", "*.md"), recursive=True)):
    with io.open(md, encoding="utf-8") as f:
        t = f.read()

    def repl(m):
        prefix, stem, ext = m.group(1), m.group(2), m.group(3)
        new = os.path.join(ASSETS, stem + "." + target)
        if not os.path.exists(new):
            return m.group(0)            # 目标格式不存在，保持原样
        if ext == target:
            return m.group(0)
        return f"{prefix}.{target}"

    nt = pat.sub(repl, t)
    if nt != t:
        with io.open(md, "w", encoding="utf-8", newline="\n") as f:
            f.write(nt)
        n = len(pat.findall(t))
        changed.append((os.path.relpath(md, ROOT), n))

for name, n in changed:
    print(f"改 {name}（原文含 {n} 处 assets 引用）")
print(f"共 {len(changed)} 个文件，目标格式 = {target}")
