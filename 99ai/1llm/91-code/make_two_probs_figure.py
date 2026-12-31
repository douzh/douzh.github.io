"""10-llm-basics/03 区分图：模型直接输出的“一排概率” vs 乘出来的“整句概率”。

上图 = 语言模型直接输出的东西（一排 50257 个数，和为 1）。
下图 = 拿这些输出乘出来的东西（一句话一个数，模型从不输出它）。
条形数值沿用 lm-machine 那张图（0.50/0.15/0.07/0.05/0.03/0.20，和 = 1.00）；
下方玩具账用正文同一组数 0.10 × 0.30 × 0.50。
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Rectangle, FancyArrowPatch

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-two-probs"

BLUE = "#2b6cb0"
GREEN = "#2f855a"
ORANGE = "#c05621"
GREY = "#4a5568"

fig = plt.figure(figsize=(13.0, 7.4))
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, 100)
ax.set_ylim(0, 100)
ax.axis("off")


def box(x, y, w, h, text, fc, ec, fs=13, weight="normal"):
    ax.add_patch(FancyBboxPatch((x, y), w, h,
                                boxstyle="round,pad=0.5,rounding_size=1.4",
                                fc=fc, ec=ec, lw=1.8, zorder=3))
    ax.text(x + w / 2, y + h / 2, text, ha="center", va="center",
            fontsize=fs, color="#1a202c", zorder=4, weight=weight)


def arrow(x1, y1, x2, y2, color=GREY, lw=1.8, style="-|>", rad=0.0):
    ax.add_patch(FancyArrowPatch((x1, y1), (x2, y2), arrowstyle=style,
                                 mutation_scale=16, lw=lw, color=color,
                                 connectionstyle=f"arc3,rad={rad}", zorder=2))


# ─────────── 上半：模型直接输出 ───────────
ax.text(2, 96, "① 模型直接输出的：下一个 token 的一排概率", fontsize=15.5,
        color=BLUE, weight="bold")

tokens = ["床", "前", "明", "月"]
for i, t in enumerate(tokens):
    box(3 + i * 5.4, 79, 4.8, 8.0, t, "#ebf8ff", BLUE, fs=15)

arrow(25.4, 83.0, 28.6, 83.0)
box(29.0, 76.5, 15.0, 13.0, "语言模型", "#bee3f8", BLUE, fs=14, weight="bold")
arrow(44.6, 83.0, 47.8, 83.0)

vals = [0.50, 0.15, 0.07, 0.05, 0.03, 0.20]
names = ["疑", "，", "明", "霜", "光", "其余 50252 个"]
SCALE = 42.0
ys = [91.0, 87.4, 83.8, 80.2, 76.6, 73.0]
for v, nm, y in zip(vals, names, ys):
    w = v * SCALE
    fc = "#9ae6b4" if nm.startswith("其余") else "#fbd38d"
    ax.add_patch(Rectangle((49, y), max(w, 0.6), 2.6, fc=fc, ec="#b7791f",
                           lw=0.9, zorder=3))
    ax.text(49 + w + 1.0, y + 1.3, f"{nm} {v:.2f}", va="center",
            fontsize=11, color="#1a202c")

ax.text(49, 68.5, "一共 50257 个数，加起来 = 1.000", fontsize=11.5, color=GREY)
ax.text(49, 64.5, "最后选中哪一个，是采样策略的事，不是模型的事",
        fontsize=11.5, color=GREY)

# ─────────── 下半：乘出来的整句概率 ───────────
ax.text(2, 56, "② 拿这些输出乘出来的：一句话（三个 token）的概率",
        fontsize=15.5, color=GREEN, weight="bold")

groups = [
    ("P(床 | 句首) = 0.10", 0.10),
    ("P(前 | 床) = 0.30", 0.30),
    ("P(明 | 床前) = 0.50", 0.50),
]
BASE_Y = 20.0
HS = [4.0, 6.5, 4.8]  # 同一排里其他候选，示意用，不给数值
for gi, (label, p) in enumerate(groups):
    cx = 7 + gi * 19.0
    for pi, h in enumerate(HS):
        ax.add_patch(Rectangle((cx + pi * 3.0, BASE_Y), 2.4, h,
                               fc="#e2e8f0", ec="#a0aec0", lw=0.9, zorder=3))
    h = p * 52
    ax.add_patch(Rectangle((cx + 3 * 3.0, BASE_Y), 2.4, h, fc="#f6ad55",
                           ec=ORANGE, lw=1.2, zorder=3))
    ax.text(cx + 3 * 3.0 + 1.2, BASE_Y + h + 1.8, f"{p:.2f}", fontsize=11.5,
            color=ORANGE, weight="bold")
    ax.text(cx + 4.2, BASE_Y - 4.8, label, fontsize=11, color=GREY, ha="center")

# 三根高亮柱 → 乘号
for gi, p in enumerate([0.10, 0.30, 0.50]):
    cx = 7 + gi * 19.0 + 3 * 3.0 + 2.4
    arrow(cx, BASE_Y + p * 52, 67.5, 38.0, color=ORANGE, lw=1.3, rad=0.10)

ax.text(70.5, 38.0, "×", fontsize=27, color=ORANGE, ha="center", va="center",
        weight="bold")
arrow(73.5, 38.0, 77.5, 38.0, color=GREEN, lw=2.0)
box(78.0, 32.5, 17.5, 11.0, "0.015", "#c6f6d5", GREEN, fs=23, weight="bold")
ax.text(86.7, 29.0, "这句话的概率", fontsize=11.5, color=GREEN, ha="center")

ax.text(2, 8.0, "0.10 × 0.30 × 0.50 = 0.015；模型全程没有输出过这个数，它是乘出来的",
        fontsize=13, color=GREEN, weight="bold")

# 分区分隔线
ax.plot([2, 98], [59.5, 59.5], ls=(0, (4, 3)), lw=1.2, color="#cbd5e0")

fig.savefig(OUT + ".png", dpi=170, facecolor="white")
fig.savefig(OUT + ".svg", facecolor="white")

print("0.10 * 0.30 * 0.50 =", 0.10 * 0.30 * 0.50)
print("上排概率和 =", sum(vals))
print("saved:", OUT)
