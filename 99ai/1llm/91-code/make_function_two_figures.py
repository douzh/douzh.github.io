# -*- coding: utf-8 -*-
"""05 篇"函数二"两张图：
A. softmax：75 个分数 -> 75 个概率
B. 交叉熵：75 个概率里只挑正确那一个 -> 一个数

数字取自 91-code/softmax_next_token.py 的手算复核段（logits 前五与概率一致）：
分数 1.884 / -0.008 / -0.701 / -0.842 / -1.042，
概率 0.504 / 0.076 / 0.038 / 0.033 / 0.027，其余 70 字合计 0.322，总和 1.000，
交叉熵 -ln 0.504 = 0.686。
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY, LINE = "#2d3748", "#718096", "#a0aec0"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

names = ["疑", "照", "。", "处", "雨"]
logits = [1.884, -0.008, -0.701, -0.842, -1.042]
probs = [0.504, 0.076, 0.038, 0.033, 0.027]
TAIL = 0.322

# ======================= 图 A：softmax =======================
figA, (axL, axR) = plt.subplots(1, 2, figsize=(14, 5.0))
ys = np.arange(len(names))[::-1]

axL.barh(ys, logits, height=0.55,
         color=[RED if n == "疑" else "#a0aec0" for n in names], edgecolor="none")
axL.axvline(0, color=INK, lw=1.0, ls="--", alpha=0.6)
for y, z in zip(ys, logits):
    axL.text(z + (0.07 if z >= 0 else -0.07), y, f"{z:.3f}",
             va="center", ha="left" if z >= 0 else "right", fontsize=10.5, color=INK)
axL.set_yticks(ys)
axL.set_yticklabels(names, fontsize=11)
axL.set_xlim(-1.5, 2.5)
axL.set_title("① 分数（logits）：可正可负，没有上限也没有下限", fontsize=12, color=INK, pad=10)
axL.set_xlabel("分数大小", fontsize=10, color=GREY)
for s in ("top", "right"):
    axL.spines[s].set_visible(False)

axR.barh(ys, probs, height=0.55,
         color=[RED if n == "疑" else "#a0aec0" for n in names], edgecolor="none")
for y, p in zip(ys, probs):
    axR.text(p + 0.010, y, f"{p:.3f}", va="center", ha="left", fontsize=10.5, color=INK)
axR.barh([-1.05], [TAIL], height=0.55, color="#e2e8f0", edgecolor="none")
axR.text(TAIL + 0.010, -1.05, f"合计 {TAIL:.3f}", va="center", ha="left", fontsize=10, color=GREY)
axR.set_yticks(list(ys) + [-1.05])
axR.set_yticklabels(names + ["其余 70 字"], fontsize=11)
axR.set_xlim(0, 0.62)
axR.set_ylim(-1.6, 4.6)
axR.set_title("② 概率：都在 0~1，加起来正好 1.000", fontsize=12, color=INK, pad=10)
axR.set_xlabel("概率", fontsize=10, color=GREY)
for s in ("top", "right"):
    axR.spines[s].set_visible(False)

figA.text(0.5, 0.52, "每一格取 $e$ 的幂\n再除以所有格子的总和\n\n0.504+0.076+0.038\n+0.033+0.027+0.322\n= 1.000",
          ha="center", va="center", fontsize=10.5, color=INK, linespacing=1.7)
figA.suptitle("softmax：把 75 个分数变成 75 个概率", fontsize=15, color=INK, weight="bold", y=0.99)
figA.subplots_adjust(left=0.06, right=0.97, top=0.84, bottom=0.16, wspace=0.55)
for ext in ("png", "svg"):
    path = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\softmax-stage." + ext
    figA.savefig(path, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", path)

# ======================= 图 B：交叉熵 =======================
figB, ax = plt.subplots(figsize=(13.5, 5.2))
ax.set_xlim(0, 13.5)
ax.set_ylim(0.35, 5.5)
ax.axis("off")

size, yc = 0.80, 2.95
x0 = 0.62
cells = [("疑", "0.504"), ("照", "0.076"), ("。", "0.038"), ("处", "0.033"),
         ("雨", "0.027"), ("…", "…"), ("…", "…"), ("…", "0.13")]
for i, (ch, val) in enumerate(cells):
    x = x0 + i * (size + 0.15)
    hot = (i == 0)
    ax.add_patch(FancyBboxPatch((x, yc - size / 2), size, size,
                                boxstyle="round,pad=0.02,rounding_size=0.08",
                                fc="#ffe8d6" if hot else "#f7fafc",
                                ec=RED if hot else "#cbd5e0", lw=2.2 if hot else 1.2))
    ax.text(x + size / 2, yc + 0.02, val, ha="center", va="center",
            fontsize=11.5 if hot else 10, color=RED if hot else GREY,
            weight="bold" if hot else "normal")
    ax.text(x + size / 2, yc - size / 2 - 0.26, ch, ha="center", va="center",
            fontsize=12 if hot else 10, color=RED if hot else GREY,
            weight="bold" if hot else "normal")

ax.text(x0, yc - size / 2 - 0.72, "75 个候选，一个一格，格子里是它的概率（其余用…省略）",
        ha="left", va="center", fontsize=10, color=INK)

# 折线：从正确那一格顶上升起，跨过格子行，落到损失框顶
bx, by, bw, bh = 11.30, 2.95, 3.80, 1.90
ax.plot([x0 + size / 2, x0 + size / 2, bx], [yc + size / 2 + 0.04, 4.32, 4.32],
        color=RED, lw=1.6, solid_capstyle="round")
ax.add_patch(FancyArrowPatch((bx, 4.32), (bx, by + bh / 2 + 0.08),
                             arrowstyle="-|>", mutation_scale=15, color=RED, lw=1.6))
ax.text(x0 + size / 2 + 0.15, 4.44, "只把正确这一格挑出来", ha="left", va="bottom",
        fontsize=10, color=RED)

ax.add_patch(FancyBboxPatch((bx - bw / 2, by - bh / 2), bw, bh,
                            boxstyle="round,pad=0.12", fc="#fffaf0", ec=RED, lw=2.0))
ax.text(bx, by + 0.60, "损失", ha="center", va="center", fontsize=11, color=RED, weight="bold")
ax.text(bx, by + 0.06, "L = −ln p（疑）", ha="center", va="center", fontsize=11.5, color=INK)
ax.text(bx, by - 0.48, r"$= -\ln 0.504 = 0.686$", ha="center", va="center", fontsize=11.5, color=INK)

ax.text(0.55, 1.30, "另外 74 个概率不直接进式子，但它们通过 softmax 的分母吊着 0.504——把 0.504 抬上去，损失照样会变。",
        ha="left", va="center", fontsize=9.8, color=INK)
ax.text(0.55, 0.75, r"$p=1$ 时 $-\ln 1 = 0$（全对不罚）；$p$ 越接近 0，罚得越狠，而且没有上限。",
        ha="left", va="center", fontsize=9.8, color=GREY)

ax.text(6.75, 5.18, "交叉熵：75 个概率 → 一个数（只罚正确那一个）",
        ha="center", va="center", fontsize=15, color=INK, weight="bold")

for ext in ("png", "svg"):
    path = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\crossentropy-stage." + ext
    figB.savefig(path, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", path)
