# -*- coding: utf-8 -*-
"""10-llm-basics/04 两张配图：
A. lm-shift：输入与标签是同一段文本错开一位，一个窗口自动造出 n−1 个样本
B. lm-sampling：同一批 logits，四种抽法的分布对比（数字与笔记手算一致）
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

# ================= A. 错开一位 =================
figA, ax = plt.subplots(figsize=(13.0, 4.6))
ax.set_xlim(0, 13.0)
ax.set_ylim(0, 4.72)
ax.axis("off")

chars = ["床", "前", "明", "月", "光", "，", "疑", "是"]
labels = ["前", "明", "月", "光", "，", "疑", "是", "霜"]
bw, gap, x0 = 1.22, 0.10, 1.35
yt, yb = 2.95, 1.05

for i, c in enumerate(chars):
    x = x0 + i * (bw + gap)
    ax.add_patch(FancyBboxPatch((x, yt), bw, 0.86, boxstyle="round,pad=0.02,rounding_size=0.08",
                                fc="#ebf8ff", ec=BLUE, lw=1.4))
    ax.text(x + bw / 2, yt + 0.43, c, ha="center", va="center", fontsize=14, color=INK)

for i, c in enumerate(labels):
    x = x0 + i * (bw + gap)
    ax.add_patch(FancyBboxPatch((x, yb), bw, 0.86, boxstyle="round,pad=0.02,rounding_size=0.08",
                                fc="#fffaf0", ec=ORANGE, lw=1.4))
    ax.text(x + bw / 2, yb + 0.43, c, ha="center", va="center", fontsize=14, color=INK)

for i in range(7):
    x1 = x0 + i * (bw + gap) + bw / 2
    x2 = x0 + (i + 1) * (bw + gap) + bw / 2
    ax.add_patch(FancyArrowPatch((x1, yt - 0.04), (x2, yb + 0.90), arrowstyle="-|>",
                                 mutation_scale=13, color="#a0aec0", lw=1.3,
                                 connectionstyle="arc3,rad=-0.12"))

ax.text(0.15, 3.38, "输入 x", fontsize=10.5, color=BLUE, weight="bold")
ax.text(0.15, 1.48, "标签 y", fontsize=10.5, color=ORANGE, weight="bold")
ax.text(0.15, 0.68, "（整体右移一格）", fontsize=9.4, color=GREY)

ax.text(0.15, 4.36, "一个 8 字的窗口，自动造出 7 个训练样本；一个 2048 的窗口，就是 2047 个。", fontsize=10.5, color=INK)

ax.text(0.15, 0.22, "标签不是人标的：把同一段文本错开一位，答案就是它自己——这叫自监督。",
        fontsize=10.2, color=INK)

ax.set_title("训练数据长什么样：输入和标签是同一段话，只差一格",
             fontsize=14.5, color=INK, weight="bold", pad=12)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-shift." + ext
    figA.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= B. 采样策略 =================
probs = {
    "贪心 / T→0": [1.0, 0.0, 0.0],
    "T = 1（原样）": [0.665, 0.245, 0.090],
    "T = 2（抹平）": [0.506, 0.307, 0.186],
    "T = 0.5（更尖）": [0.867, 0.117, 0.016],
    "top-p = 0.8（砍尾）": [0.731, 0.269, 0.0],
}
order = ["T = 0.5（更尖）", "T = 1（原样）", "T = 2（抹平）", "top-p = 0.8（砍尾）"]

figB, axes = plt.subplots(1, 4, figsize=(13.4, 4.3), sharey=True)
for ax, key in zip(axes, order):
    vals = probs[key]
    cols = [GREEN, "#a0aec0", "#cbd5e0"]
    bars = ax.bar(["第1", "第2", "第3"], vals, color=cols, width=0.62, edgecolor="none")
    for b, v in zip(bars, vals):
        if key.startswith("top-p") and v == 0:
            b.set_color("white")
            b.set_edgecolor("#cbd5e0")
            b.set_linestyle("--")
            ax.text(b.get_x() + b.get_width() / 2, 0.045, "砍掉", ha="center",
                    fontsize=9.5, color=RED)
        else:
            ax.text(b.get_x() + b.get_width() / 2, v + 0.035, f"{v:.3f}",
                    ha="center", fontsize=10, color=INK)
    ax.set_ylim(0, 1.18)
    ax.set_title(key, fontsize=11.5, color=INK, pad=8)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    ax.tick_params(colors=GREY, labelsize=10)
    ax.grid(True, axis="y", color="#edf2f7", lw=1.0)
    ax.set_axisbelow(True)
    ax.set_ylabel("概率", fontsize=9.6, color=GREY) if ax is axes[0] else None

axes[3].text(1.0, 1.04, "只留前 2 个\n重归一化到 1", fontsize=9.2, color=RED, ha="center", linespacing=1.4)

figB.suptitle("同一批 logits [2, 1, 0]，换一种抽法就是另一种风格", fontsize=15,
              color=INK, weight="bold", y=0.99)
figB.subplots_adjust(top=0.80, bottom=0.13, left=0.055, right=0.985, wspace=0.22)
figB.text(0.5, 0.015, "温度改的是“抽之前的分布”，top-p 改的是“只在多小的候选集里抽”——都不改模型本身的知识。",
          ha="center", fontsize=10, color=GREY)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-sampling." + ext
    figB.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)
