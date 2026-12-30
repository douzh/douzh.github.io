# -*- coding: utf-8 -*-
"""10-llm-basics/05 两张配图（数字全部来自 91-code/char_lm_demo.py 的实测输出）：
A. char-lm-overfit：10 轮的训练/验证 PPL 双曲线，第 3 轮分叉
B. char-lm-data：参数量 vs 语料量，与 Chinchilla 口径差三个数量级
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, RED = "#2b6cb0", "#c53030"

# ================= A. 双曲线 =================
rounds = np.arange(1, 11)
train = [219.02, 44.02, 12.46, 3.37, 1.51, 1.18, 1.09, 1.06, 1.04, 1.04]
valid = [57.63, 36.35, 31.38, 33.32, 40.38, 46.49, 51.39, 55.19, 56.38, 59.06]

figA, ax = plt.subplots(figsize=(11.4, 5.8))
ax.plot(rounds, train, "o-", color=BLUE, lw=2.4, ms=6, label="训练 PPL（1.08 万字）")
ax.plot(rounds, valid, "o-", color=RED, lw=2.4, ms=6, label="验证 PPL（1200 字，没见过）")

ax.set_yscale("log")
ax.axvline(3, ls="--", lw=1.4, color=RED, alpha=0.55)
ax.plot(3, 31.38, "o", ms=13, mfc="none", mec=RED, mew=2.2, zorder=5)
ax.annotate("第 3 轮：验证最低 31.38\n再练下去只会更差", xy=(3, 31.38), xytext=(4.35, 12),
            fontsize=10.5, color=RED,
            arrowprops=dict(arrowstyle="-|>", color=RED, lw=1.3))
ax.annotate("训练 PPL 掉到 1.04\n（几乎背下来了）", xy=(10, 1.04), xytext=(7.6, 0.42),
            fontsize=10.5, color=BLUE,
            arrowprops=dict(arrowstyle="-|>", color=BLUE, lw=1.3))
ax.annotate("验证爬到 59.06", xy=(10, 59.06), xytext=(7.4, 120),
            fontsize=10.5, color=RED,
            arrowprops=dict(arrowstyle="-|>", color=RED, lw=1.3))

ax.set_xlabel("训练轮次（epoch）", fontsize=11, color=GREY)
ax.set_ylabel("困惑度 PPL（对数刻度，越低越好）", fontsize=11, color=GREY)
ax.set_xticks(rounds)
ax.set_ylim(0.35, 320)
ax.tick_params(colors=GREY, labelsize=10)
for s in ("top", "right"):
    ax.spines[s].set_visible(False)
for s in ("left", "bottom"):
    ax.spines[s].set_color("#cbd5e0")
ax.grid(True, color="#edf2f7", lw=1.0)
ax.set_axisbelow(True)
ax.legend(fontsize=10, frameon=False, loc="lower left")

ax.set_title("过拟合在语言模型上最难看的样子：训练一路降到 1.04，验证从 31 涨到 59",
             fontsize=13.5, color=INK, weight="bold", pad=13)
figA.text(0.5, 0.012, "数据：char_lm_demo.py 真实输出（ctx=16、emb=64、hid=256，558,041 个参数）",
          ha="center", fontsize=9.2, color="#a0aec0")
figA.subplots_adjust(bottom=0.17)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\char-lm-overfit." + ext
    figA.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= B. 参数 vs 数据 =================
items = [
    ("这个实验的训练语料", 10800, "#bee3f8", "10,800 个字符"),
    ("这个模型的参数", 558041, "#fefcbf", "558,041 个"),
    ("按 Chinchilla 该配的数据", 558041 * 20, "#c6f6d5", "约 1116 万 token"),
]
figB, ax = plt.subplots(figsize=(11.4, 4.4))
ys = [2, 1, 0]
for (name, v, c, lab), y in zip(items, ys):
    ax.barh(y, v, height=0.52, color=c, edgecolor="#a0aec0")
    ax.text(v * 1.12, y, lab, va="center", ha="left", fontsize=10.5, color=INK)
ax.set_yticks(ys)
ax.set_yticklabels([i[0] for i in items], fontsize=10.5)
ax.set_xscale("log")
ax.set_xlim(3000, 6e7)
ax.set_xlabel("数量（对数刻度）", fontsize=10.5, color=GREY)
ax.tick_params(colors=GREY, labelsize=9.5)
for s in ("top", "right"):
    ax.spines[s].set_visible(False)
for s in ("left", "bottom"):
    ax.spines[s].set_color("#cbd5e0")
ax.grid(True, axis="x", color="#edf2f7", lw=1.0)
ax.set_axisbelow(True)

ax.annotate("", xy=(558041 * 20, 1.42), xytext=(10800, 1.42),
            arrowprops=dict(arrowstyle="<|-|>", color=RED, lw=1.6))
ax.text(10800 * 18, 1.52, "相差约 1000 倍", fontsize=11, color=RED, weight="bold")

ax.set_title("为什么“参数更多”反而更差：语料只有该配的千分之一",
             fontsize=13.5, color=INK, weight="bold", pad=12)
figB.text(0.5, 0.012, "Chinchilla 经验：每个参数配约 20 个 token；558,041 × 20 ≈ 1116 万，而我们只有 1.08 万。",
          ha="center", fontsize=9.4, color="#a0aec0")
figB.subplots_adjust(bottom=0.22, left=0.27)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\char-lm-data." + ext
    figB.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)
