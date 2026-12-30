# -*- coding: utf-8 -*-
"""10-llm-basics/01 配图：BPE 十步合并链 + 四个词的最终切分。

左侧十步来自 91-code/bpe_demo.py 的真实输出；右侧切分结果同样来自它的终态。
"""
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY, LINE = "#2d3748", "#718096", "#cbd5e0"
BLUE, ORANGE, RED, GREEN, PURPLE = "#2b6cb0", "#c05621", "#c53030", "#2f855a", "#6b46c1"

steps = [
    (1, "e", "s", "es", 9),
    (2, "es", "t", "est", 9),
    (3, "est", "</w>", "est</w>", 9),
    (4, "l", "o", "lo", 7),
    (5, "lo", "w", "low", 7),
    (6, "e", "w", "ew", 6),
    (7, "ew", "est</w>", "ewest</w>", 6),
    (8, "n", "ewest</w>", "newest</w>", 6),
    (9, "low", "</w>", "low</w>", 5),
    (10, "d", "est</w>", "dest</w>", 3),
]

fig = plt.figure(figsize=(14.6, 6.4))
axL = fig.add_axes([0.035, 0.05, 0.44, 0.83])
axR = fig.add_axes([0.52, 0.05, 0.46, 0.83])

# ---------------- 左：十步合并 ----------------
axL.set_xlim(0, 10)
axL.set_ylim(0, 11.6)
axL.axis("off")

axL.text(0.05, 11.1, "训练阶段：每步只做一件事——", fontsize=12.5, color=INK, weight="bold")
axL.text(0.05, 10.55, "找出频次最高的相邻两格，合并成一个新格", fontsize=11, color=GREY)
axL.text(0.05, 10.05, "（并列时按字母序取第一个）", fontsize=9.5, color=GREY)

for i, (n, a, b, m, f) in enumerate(steps):
    y = 9.25 - i * 0.86
    if n in (3, 8, 9):
        color, weight = GREEN, "bold"
    elif n in (1, 2, 7):
        color, weight = BLUE, "normal"
    else:
        color, weight = INK, "normal"
    axL.text(0.05, y, f"{n:>2}", fontsize=10.5, color=GREY, va="center")
    axL.text(0.75, y, f"{a}  +  {b}", fontsize=10.5, color=color, va="center", weight=weight)
    axL.text(2.92, y, "→", fontsize=11, color=GREY, va="center")
    axL.text(3.12, y, m, fontsize=10.5, color=color, va="center", weight=weight)
    axL.text(5.95, y, f"频次 {f}", fontsize=9.6, color=GREY, va="center")

axL.text(0.05, 0.55, "绿：带词尾的整块  蓝：后缀 est 的链条", fontsize=9.4, color=GREY)

# ---------------- 右：四个词的终态 ----------------
axR.set_xlim(0, 10.4)
axR.set_ylim(0, 11.6)
axR.axis("off")

axR.text(0.05, 11.1, "十步之后，同样「带 est 后缀」的两个词，", fontsize=12.5, color=INK, weight="bold")
axR.text(0.05, 10.55, "切法完全不同：频次高的整块留下，频次低的被切碎", fontsize=11, color=GREY)

rows = [
    ("newest", 6, [("newest</w>", 1.0, GREEN)]),
    ("low", 5, [("low</w>", 1.0, GREEN)]),
    ("widest", 3, [("w", 0.42, "#bee3f8"), ("i", 0.34, "#bee3f8"), ("dest</w>", 0.72, "#fefcbf")]),
    ("lower", 2, [("low", 0.42, GREEN), ("e", 0.30, "#bee3f8"), ("r", 0.28, "#bee3f8"), ("</w>", 0.44, "#e2e8f0")]),
]

y0 = 8.6
for word, freq, toks in rows:
    axR.text(0.05, y0 + 0.42, word, fontsize=11.5, color=INK, weight="bold", va="center")
    axR.text(0.05, y0 - 0.35, f"×{freq}", fontsize=10, color=GREY, va="center")
    x = 2.35
    unit = 5.6 / sum(t[1] for t in toks)
    for name, w, fc in toks:
        ww = w * unit
        axR.add_patch(FancyBboxPatch((x, y0 - 0.52), ww - 0.07, 0.92,
                                     boxstyle="round,pad=0.02,rounding_size=0.09",
                                     fc=fc, ec="#a0aec0", lw=1.0))
        axR.text(x + (ww - 0.07) / 2, y0 - 0.05, name, ha="center", va="center",
                 fontsize=9.6 if len(name) > 4 else 10.5,
                 color="#1a202c" if fc != GREEN else "white")
        x += ww
    axR.text(x + 0.12, y0 - 0.05, f"{len(toks)} 个 token", fontsize=9.6, color=GREY, va="center")
    y0 -= 2.0

axR.text(0.05, 0.85, "同样 6 个字面，newest 只用 1 个 ID，widest 用 3 个。", fontsize=9.8, color=INK)
axR.text(0.05, 0.38, "模型看到的是 ID 序列，不是字符——这就是它数不清 strawberry 里几个 r 的根源。",
         fontsize=9.8, color=GREY)

fig.suptitle("BPE：切法不是语言学家定的，是频次统计出来的", fontsize=15.5, color=INK, weight="bold", y=0.965)
fig.text(0.5, 0.012, "数据：91-code/bpe_demo.py 对 low×5 / lower×2 / newest×6 / widest×3 的真实输出",
         ha="center", fontsize=9.2, color="#a0aec0")

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\tokenizer-bpe." + ext
    fig.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)
