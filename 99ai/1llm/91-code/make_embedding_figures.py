# -*- coding: utf-8 -*-
"""10-llm-basics/02 两张配图：
A. embedding-lookup：ID 只是行号，向量就是那一行
B. embedding-kingqueen：国王 − 男人 + 女人 ≈ 王后（2 维手算数值）
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch, Rectangle

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

# ================= A. 查表 =================
figA, ax = plt.subplots(figsize=(13.6, 6.4))
ax.set_xlim(0, 13.6)
ax.set_ylim(0, 6.4)
ax.axis("off")

ax.text(6.8, 6.15, "embedding 就是一张可训练的大表", fontsize=15, color=INK,
        weight="bold", ha="center")

ax.text(0.35, 5.50, "① 文本先切成 token，再映射成 ID", fontsize=11.5, color=INK, weight="bold")
ax.text(0.35, 5.02, "床前明月光，", fontsize=13.5, color=INK)
ax.text(0.35, 4.58, "[ 5187, 9002, 3321, … ]", fontsize=11, color=BLUE)

for i, tid in enumerate([5187, 9002, 3321]):
    y = 3.75 - i * 0.62
    hot = (i == 0)
    ax.add_patch(FancyBboxPatch((0.35, y), 1.30, 0.46,
                                boxstyle="round,pad=0.02,rounding_size=0.06",
                                fc="#ffe8d6" if hot else "#f7fafc",
                                ec=RED if hot else "#cbd5e0", lw=1.8 if hot else 1.0))
    ax.text(1.0, y + 0.23, str(tid), ha="center", va="center",
            fontsize=10.5, color=RED if hot else INK, weight="bold" if hot else "normal")
ax.text(1.0, 2.02, "…", fontsize=12, color=GREY, ha="center")

# 大表
tx, ty, tw, th = 7.0, 1.35, 4.3, 3.95
ax.add_patch(Rectangle((tx, ty), tw, th, fc="#f7fafc", ec="#718096", lw=1.6))
n_rows = 10
rh = th / n_rows
for r in range(1, n_rows):
    ax.plot([tx, tx + tw], [ty + r * rh, ty + r * rh], color="#e2e8f0", lw=0.8)
ax.plot([tx, tx + tw / 2], [ty + 0.5 * rh, ty + 0.5 * rh], color="#a0aec0", lw=0.8)
hot_top = ty + th - rh
ax.add_patch(Rectangle((tx, hot_top), tw, rh, fc="#ffe8d6", ec=RED, lw=2.0))
ax.text(tx + tw + 0.16, hot_top + rh / 2 + 0.12, "第 5187 行", fontsize=10.5, color=RED,
        va="center", weight="bold")
ax.text(tx + tw + 0.16, hot_top + rh / 2 - 0.24, "= 一个 768 维向量", fontsize=10, color=RED, va="center")
ax.text(tx, 5.55, "每行一个 token，每列一个维度", fontsize=9.6, color=GREY, ha="left")
ax.text(tx - 0.14, ty + th / 2, "行：词表 50257 个", fontsize=9.6, color=GREY,
        rotation=90, va="center", ha="center")

ax.add_patch(FancyArrowPatch((1.72, 4.15), (tx - 0.06, hot_top + rh / 2),
                             arrowstyle="-|>", mutation_scale=15, color=RED, lw=1.7,
                             connectionstyle="arc3,rad=-0.15"))
ax.text(4.35, 4.22, "查表 = 取第 id 行", fontsize=10.5, color=RED, ha="left")

ax.text(0.35, 0.85, "形状 (50257, 768)：参数 = 50257 × 768 ≈ 3860 万；GPT-2 small 总共 1.24 亿，这一层占 31%。",
        fontsize=10, color=INK)
ax.text(0.35, 0.38, "训练时这张表的每一行都由梯度在改，改的方向由“它周围的词”决定——这就是下一节要讲的事。",
        fontsize=10, color=GREY)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\embedding-lookup." + ext
    figA.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= B. 国王 − 男人 + 女人 =================
figB, ax = plt.subplots(figsize=(10.2, 7.2))
ax.set_xlim(-0.14, 1.44)
ax.set_ylim(-0.08, 1.18)
ax.set_aspect("equal")
for s in ("top", "right"):
    ax.spines[s].set_visible(False)
for s in ("left", "bottom"):
    ax.spines[s].set_color("#cbd5e0")
ax.set_xlabel("维度 1", fontsize=10.5, color=GREY)
ax.set_ylabel("维度 2", fontsize=10.5, color=GREY)
ax.tick_params(colors=GREY, labelsize=9.5)
ax.grid(True, color="#edf2f7", lw=1.0)
ax.set_axisbelow(True)

# 四个词的点
ax.plot(0.8, 0.1, "o", ms=12, color=BLUE, mec="white", mew=1.6, zorder=5)
ax.text(0.80, 0.015, "男人", fontsize=10.5, color=BLUE, ha="center")
ax.plot(0.9, 0.2, "o", ms=12, color=BLUE, mec="white", mew=1.6, zorder=5)
ax.text(0.95, 0.20, "国王", fontsize=10.5, color=BLUE, va="center")
ax.plot(0.1, 0.9, "o", ms=12, color=ORANGE, mec="white", mew=1.6, zorder=5)
ax.text(0.10, 0.815, "女人", fontsize=10.5, color=ORANGE, ha="center")
ax.plot(0.2, 0.95, "o", ms=12, color=ORANGE, mec="white", mew=1.6, zorder=5)
ax.text(0.255, 0.905, "王后", fontsize=10.5, color=ORANGE, va="center")

# 两条同向箭头
ax.add_patch(FancyArrowPatch((0.8, 0.1), (0.9, 0.2), arrowstyle="-|>", mutation_scale=18,
                             color=BLUE, lw=2.0, shrinkA=6, shrinkB=6))
ax.text(0.74, 0.055, "＋[0.1, 0.1]", fontsize=10, color=BLUE, ha="right")
ax.add_patch(FancyArrowPatch((0.1, 0.9), (0.2, 1.0), arrowstyle="-|>", mutation_scale=18,
                             color=ORANGE, lw=2.0, shrinkA=6, shrinkB=6))
ax.text(0.205, 0.845, "＋[0.1, 0.1]", fontsize=10, color=ORANGE, ha="left")
ax.plot(0.2, 1.0, "X", ms=13, color=GREEN, zorder=6, mew=2.4)
ax.text(0.155, 1.045, "算出来", fontsize=10.5, color=GREEN, ha="right", weight="bold")

# 数值说明框（右下空白处）
ax.text(1.02, 1.16, "男人   [0.8, 0.1]\n女人   [0.1, 0.9]\n国王   [0.9, 0.2]\n王后   [0.2, 0.95]",
        fontsize=10, color=INK, linespacing=1.9, va="top",
        bbox=dict(boxstyle="round,pad=0.5", fc="#f7fafc", ec="#cbd5e0"))
ax.text(1.02, 0.66, "国王 − 男人 + 女人\n= [0.2, 1.0]\n与真实王后余弦 ≈ 0.999",
        fontsize=10, color=GREEN, linespacing=1.6, va="top")

ax.text(-0.12, 0.42, "两条箭头方向完全相同：\n“从普通男性到王室”\n是空间里一个稳定的平移方向。",
        fontsize=10.5, color=INK, linespacing=1.7)

ax.set_title("语义关系被编码成“平移”：国王 − 男人 + 女人 ≈ 王后", fontsize=14,
             color=INK, weight="bold", pad=14)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\embedding-kingqueen." + ext
    figB.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)
