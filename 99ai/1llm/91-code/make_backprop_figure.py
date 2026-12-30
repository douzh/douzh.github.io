# -*- coding: utf-8 -*-
"""生成 05 篇配图（单链版）：一层一个神经元，只有两个权重。

神经网络画法——节点 + 连线，权重挂在连线上。
数字来自 91-code/backprop_two_layer.py：
x=2 --w1=3--> h=6 --w2=0.5--> y=3，L=(3-1)^2=4；
dL/dy=4，dL/dh=2，dL/dw2=24，dL/dw1=4；lr=0.01 后 w2=0.26、w1=2.96，L=0.291。

输出：assets/backprop-two-layer.png / .svg
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import Circle, FancyArrowPatch, FancyBboxPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY, LINE = "#2d3748", "#718096", "#a0aec0"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

fig, ax = plt.subplots(figsize=(15, 5.9))
ax.set_xlim(0, 15)
ax.set_ylim(1.95, 7.5)
ax.axis("off")

Y = 4.55
R = 0.52
X, H, Yy = np.array([2.25, Y]), np.array([6.30, Y]), np.array([10.20, Y])
Lx, Ly, Lw, Lh = 13.25, Y, 2.70, 1.45


def node(p, val, color):
    ax.add_patch(Circle(tuple(p), R, facecolor="white", edgecolor=color, lw=2.2, zorder=4))
    ax.text(p[0], p[1], val, ha="center", va="center", fontsize=14.5,
            color=color, weight="bold", zorder=5)


node(X, "2", BLUE)
node(H, "6", ORANGE)
node(Yy, "3", RED)

for p, name, color in ((X, "$x$", BLUE), (H, "$h$", ORANGE), (Yy, "$y$", RED)):
    ax.text(p[0], p[1] - R - 0.30, name, ha="center", va="center", fontsize=12, color=color)


def arrow(p0, p1, r0, r1, gap=0.12, lw=1.9):
    v = p1 - p0
    u = v / np.hypot(*v)
    a, b = p0 + u * (r0 + gap), p1 - u * (r1 + gap)
    ax.add_patch(FancyArrowPatch(tuple(a), tuple(b), arrowstyle="-|>", mutation_scale=18,
                                 color=LINE, lw=lw, shrinkA=0, shrinkB=0, zorder=2))


def wire(p0, p1, r0, r1, mid_x, w_text, g_text):
    arrow(p0, p1, r0, r1)
    ax.text(mid_x, Y + 0.22, w_text, ha="center", va="bottom", fontsize=11.5, color=INK,
            zorder=6, bbox=dict(boxstyle="round,pad=0.10", fc="white", ec="none", alpha=0.96))
    ax.text(mid_x, Y - 0.22, g_text, ha="center", va="top", fontsize=11, color=RED,
            zorder=6, bbox=dict(boxstyle="round,pad=0.10", fc="white", ec="none", alpha=0.96))


wire(X, H, R, R, 4.28, r"$w_1 = 3$", r"$\partial L/\partial w_1 = 4$")
wire(H, Yy, R, R, 8.26, r"$w_2 = 0.5$", r"$\partial L/\partial w_2 = 24$")

ax.text(H[0], Y + 1.18, r"$\partial L/\partial h = 2$", ha="center", va="center", fontsize=12, color=RED)
ax.text(Yy[0], Y + 1.18, r"$\partial L/\partial y = 4$", ha="center", va="center", fontsize=12, color=RED)

# 损失框
ax.add_patch(FancyBboxPatch((Lx - Lw / 2, Ly - Lh / 2), Lw, Lh,
                            boxstyle="round,pad=0.12", fc="#fffaf0", ec=RED, lw=2.0, zorder=3))
ax.text(Lx, Ly + 0.42, "损失（差多少）", ha="center", va="center", fontsize=11, color=RED, weight="bold")
ax.text(Lx, Ly - 0.10, r"$L=(3-1)^2$", ha="center", va="center", fontsize=11, color=INK)
ax.text(Lx, Ly - 0.60, r"$=4$", ha="center", va="center", fontsize=11.5, color=INK)
arrow(Yy, np.array([Lx - Lw / 2, Y]), R, 0.0, gap=0.10, lw=1.7)

# 列标题
ax.text(X[0], 6.35, "输入", ha="center", va="center", fontsize=12, color=BLUE, weight="bold")
ax.text(H[0], 6.35, "第一层（1 个神经元）", ha="center", va="center", fontsize=12, color=ORANGE, weight="bold")
ax.text(Yy[0], 6.35, "第二层（1 个神经元）", ha="center", va="center", fontsize=12, color=RED, weight="bold")
ax.text(Lx, 6.35, "答案 1", ha="center", va="center", fontsize=11.5, color=GREY)

# 标题与脚注
ax.text(7.5, 7.22, "单链：两层、每层一个神经元，整条网络只有两个权重",
        ha="center", va="center", fontsize=16, color=INK, weight="bold")
ax.text(7.5, 6.82, "圆内是前向算出的值，圆下是它的名字，连线上挂着的才是参数",
        ha="center", va="center", fontsize=10.5, color=GREY)

ax.text(0.55, 3.10, "黑字 = 这条线现在的权重（整个网络只有这两个数要改）        红字 = 这一轮它该挪的分量，从损失往回乘出来的",
        ha="left", va="center", fontsize=10.5, color=INK)
ax.text(0.55, 2.62, r"更新：$w \leftarrow w - 0.01 \times$ 红字，得 $w_2 = 0.5 - 0.01\times24 = 0.26$、"
                    r"$w_1 = 3 - 0.01\times4 = 2.96$",
        ha="left", va="center", fontsize=10.5, color=GREEN)
ax.text(0.55, 2.16, r"再算一轮：$h = 2.96\times2 = 5.92$、$y = 0.26\times5.92 = 1.54$，损失 $0.29$；四轮之后到 $0.0023$",
        ha="left", va="center", fontsize=10.5, color=GREY)

fig.subplots_adjust(left=0.01, right=0.99, top=0.99, bottom=0.01)
for ext in ("png", "svg"):
    path = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\backprop-two-layer." + ext
    fig.savefig(path, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", path)
