"""生成 03 篇配图：两层网络的前向与反向传播计算图。

输出：assets/backprop-two-layer.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#dd6b20", "#c53030", "#2f855a"
FILL_B, FILL_O, FILL_R, FILL_G = "#ebf4ff", "#fffaf0", "#fff5f5", "#f0fff4"

fig, ax = plt.subplots(figsize=(15, 8), dpi=160)
ax.set_xlim(0, 15)
ax.set_ylim(0, 8)
ax.axis("off")


def box(cx, cy, w, h, title, sub=None, edge=BLUE, fill=FILL_B, tfs=13, sfs=9):
    ax.add_patch(FancyBboxPatch((cx - w / 2, cy - h / 2), w, h,
                                boxstyle="round,pad=0.06,rounding_size=0.14",
                                linewidth=1.6, edgecolor=edge, facecolor=fill, zorder=3))
    if sub:
        ax.text(cx, cy + h * 0.18, title, ha="center", va="center",
                fontsize=tfs, color=edge, zorder=4)
        ax.text(cx, cy - h * 0.26, sub, ha="center", va="center",
                fontsize=sfs, color="#4a5568", zorder=4)
    else:
        ax.text(cx, cy, title, ha="center", va="center",
                fontsize=tfs, color=edge, zorder=4)


def arrow(p1, p2, color="#4a5568", lw=1.7, rad=0.0, ls="-"):
    ax.annotate("", xy=p2, xytext=p1, zorder=2,
                arrowprops=dict(arrowstyle="-|>", color=color, lw=lw, linestyle=ls,
                                connectionstyle=f"arc3,rad={rad}"))


ax.text(7.5, 7.6, "两层网络：前向算损失（蓝）→ 反向传梯度（红）→ 更新参数（绿）",
        ha="center", va="center", fontsize=17, color="#1a202c", weight="bold")

# ---------------- 前向 ----------------
FY = 6.0
box(1.25, FY, 1.5, 1.0, "$x = 2$", "输入")
box(3.25, FY, 1.6, 1.0, "$\\times\\, w_1 = 3$", "第一层权重（参数）", ORANGE, FILL_O, 12.5, 8)
box(5.25, FY, 1.6, 1.0, "$h = 6$", "$w_1 \\cdot x = 6$")
box(7.25, FY, 1.6, 1.0, "$\\times\\, w_2 = 0.5$", "第二层权重（参数）", ORANGE, FILL_O, 12, 8)
box(9.25, FY, 1.6, 1.0, "$y = 3$", "$w_2 \\cdot h = 3$")
box(12.1, FY, 2.6, 1.15, "$L = 4$", "$(y-t)^2=(3-1)^2$", BLUE, FILL_B, 15, 9)

for a, b in [(2.0, 2.45), (4.05, 4.45), (6.05, 6.45), (8.05, 8.45), (10.05, 10.8)]:
    arrow((a, FY), (b, FY), BLUE, 1.9)

ax.text(11.9, 6.82, "与正确答案 $t = 1$ 比", ha="center", fontsize=8.5, color=BLUE)
ax.text(0.25, FY + 0.92, "前向：从左往右，逐个算出数", ha="left", fontsize=11.5,
        color=BLUE, weight="bold")

# ---------------- 反向主链 ----------------
RY = 3.85
box(9.25, RY, 2.5, 1.15, "$dL/dy = 4$", "$2(y-t) = 2 \\times 2$", RED, FILL_R, 12, 8.5)
box(5.25, RY, 2.5, 1.15, "$dL/dh = 2$", "$dL/dy \\times w_2 = 4 \\times 0.5$", RED, FILL_R, 12, 8.5)

arrow((12.1, FY - 0.58), (9.25, RY + 0.58), RED, 1.7, 0.15)
ax.text(11.6, 4.95, "$L$ 的坡度先传回 $y$", ha="center", fontsize=8.5, color=RED)

arrow((7.95, RY), (6.55, RY), RED, 1.7)
ax.text(7.25, RY + 0.2, "乘 $w_2$", ha="center", fontsize=8.5, color=RED)

# ---------------- 权重梯度 ----------------
WY = 2.3
box(7.25, WY, 2.5, 1.15, "$dL/dw_2 = 24$", "$dL/dy \\times h = 4 \\times 6$", RED, FILL_R, 12, 8.5)
box(3.25, WY, 2.5, 1.15, "$dL/dw_1 = 4$", "$dL/dh \\times x = 2 \\times 2$", RED, FILL_R, 12, 8.5)

arrow((9.25, RY - 0.58), (7.25, WY + 0.58), RED, 1.7, 0.12)
ax.text(8.55, 2.95, "乘 $h = 6$", ha="center", fontsize=8.5, color=RED)

arrow((5.25, RY - 0.58), (3.25, WY + 0.58), RED, 1.7, 0.12)
ax.text(4.55, 2.95, "乘 $x = 2$", ha="center", fontsize=8.5, color=RED)

arrow((4.1, RY + 0.12), (1.0, RY + 0.12), RED, 1.4, 0.0, ls=(0, (4, 3)))
ax.text(2.4, RY + 0.5, "再往左是输入 $x$，它不需要更新", ha="center", fontsize=8, color="#718096")

ax.text(0.25, RY + 0.92, "反向：从损失出发，每退一层乘一次局部导数", ha="left",
        fontsize=11.5, color=RED, weight="bold")

# ---------------- 更新 ----------------
ax.add_patch(FancyBboxPatch((1.0, 0.42), 13.0, 0.8,
                            boxstyle="round,pad=0.05,rounding_size=0.12",
                            linewidth=1.4, edgecolor=GREEN, facecolor=FILL_G, zorder=3))
ax.text(7.5, 0.82, "更新（学习率 0.01）：$w_2 \\leftarrow 0.5 - 0.01 \\times 24 = 0.26$　　 "
                  "$w_1 \\leftarrow 3 - 0.01 \\times 4 = 2.96$", ha="center", va="center",
        fontsize=12.5, color=GREEN, zorder=4)

ax.text(0.25, 0.82, "改参数", ha="left", va="center", fontsize=11.5, color=GREEN, weight="bold")

plt.tight_layout()
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\backprop-two-layer.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\backprop-two-layer.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/backprop-two-layer.png")
