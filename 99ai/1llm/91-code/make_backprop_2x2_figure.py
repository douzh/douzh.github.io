# -*- coding: utf-8 -*-
"""05 篇配图：两层、每层两个神经元的前向与反向。
数字全部来自 91-code/backprop_two_by_two.py 实跑：
输入 (2,1) -> h=(3,1) -> y=(4,2) -> L=10；dy=(6,2)，dh=(8,4)，
dW1=[[16,8],[8,4]]，dW2=[[18,6],[6,2]]，lr=0.01 更新后 L=3.29。
"""
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Circle, FancyArrowPatch, FancyBboxPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY, LINE = "#2d3748", "#718096", "#a0aec0"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

fig, ax = plt.subplots(figsize=(16, 9))
ax.set_xlim(0, 16)
ax.set_ylim(0, 9)
ax.axis("off")

# ---------- 节点 ----------
X1, X2 = (1.9, 6.6), (1.9, 3.5)
H1, H2 = (6.3, 6.6), (6.3, 3.5)
Y1, Y2 = (10.7, 6.6), (10.7, 3.5)
R = 0.38

def node(p, val, color):
    ax.add_patch(Circle(p, R, facecolor="white", edgecolor=color, lw=2.0, zorder=4))
    ax.text(p[0], p[1], val, ha="center", va="center", fontsize=12.5,
            color=color, weight="bold", zorder=5)

node(X1, "2", BLUE)
node(X2, "1", BLUE)
node(H1, "3", ORANGE)
node(H2, "1", ORANGE)
node(Y1, "4", RED)
node(Y2, "2", RED)

# ---------- 连线 + 线上两个数字（黑：权重，红：梯度） ----------
def wire(p0, p1, w, g, lab_xy):
    ax.add_patch(FancyArrowPatch(p0, p1, arrowstyle="-|>", mutation_scale=14,
                                 color=LINE, lw=1.4, shrinkA=22, shrinkB=24,
                                 zorder=2))
    ax.text(lab_xy[0], lab_xy[1] + 0.20, w, ha="center", va="bottom",
            fontsize=10, color=INK, zorder=6,
            bbox=dict(boxstyle="round,pad=0.12", fc="white", ec="none", alpha=0.92))
    ax.text(lab_xy[0], lab_xy[1] - 0.20, g, ha="center", va="top",
            fontsize=10.5, color=RED, weight="bold", zorder=6,
            bbox=dict(boxstyle="round,pad=0.12", fc="white", ec="none", alpha=0.92))

wire(X1, H1, "1", "16", (3.55, 6.6))
wire(X1, H2, "1", "8", (3.30, 5.62))
wire(X2, H1, "1", "8", (3.30, 4.46))
wire(X2, H2, "−1", "4", (3.55, 3.5))

wire(H1, Y1, "1", "18", (8.70, 6.6))
wire(H1, Y2, "1", "6", (7.72, 5.60))
wire(H2, Y1, "1", "6", (7.72, 4.45))
wire(H2, Y2, "−1", "2", (8.70, 3.5))

# ---------- 传回来的梯度（节点上方红字） ----------
ax.text(6.3, 7.55, r"$\partial L/\partial h_1=8$", ha="center", va="center",
        fontsize=10.5, color=RED)
ax.text(6.3, 2.55, r"$\partial L/\partial h_2=4$", ha="center", va="center",
        fontsize=10.5, color=RED)
ax.text(10.7, 7.55, r"$\partial L/\partial y_1=6$", ha="center", va="center",
        fontsize=10.5, color=RED)
ax.text(10.7, 2.55, r"$\partial L/\partial y_2=2$", ha="center", va="center",
        fontsize=10.5, color=RED)

# ---------- 损失框 ----------
Lx, Ly, Lw, Lh = 14.15, 5.05, 3.35, 1.9
ax.add_patch(FancyBboxPatch((Lx - Lw / 2, Ly - Lh / 2), Lw, Lh,
                            boxstyle="round,pad=0.12", fc="#fffaf0", ec=RED, lw=1.8, zorder=3))
ax.text(Lx, Ly + 0.62, "损失（差多少）", ha="center", va="center", fontsize=10.5, color=RED, weight="bold")
ax.text(Lx, Ly + 0.02, r"$L=(4-1)^2+(2-1)^2$", ha="center", va="center", fontsize=10.5, color=INK)
ax.text(Lx, Ly - 0.55, "= 9 + 1 = 10", ha="center", va="center", fontsize=11, color=INK)
for src in (Y1, Y2):
    ax.add_patch(FancyArrowPatch((src[0] + R + 0.05, src[1]), (Lx - Lw / 2 - 0.12, Ly),
                                 arrowstyle="-|>", mutation_scale=13, color=LINE, lw=1.3,
                                 connectionstyle="arc3,rad=0.0", zorder=2))

# ---------- 列标题 ----------
for x, title, color in ((1.9, "输入", BLUE), (6.3, "隐藏层（2 个神经元）", ORANGE),
                        (10.7, "输出层（2 个神经元）", RED)):
    ax.text(x, 7.95, title, ha="center", va="center", fontsize=11.5, color=color, weight="bold")

ax.text(1.9, 5.05, "给定\n不改", ha="center", va="center", fontsize=9, color=GREY)
ax.text(14.2, 7.95, "答案 (1, 1)", ha="center", va="center", fontsize=10.5, color=GREY)

# ---------- 标题与脚注 ----------
ax.text(8.0, 8.62, "两层、每层两个神经元：前向一遍（黑），反向一遍（红）",
        ha="center", va="center", fontsize=15.5, color=INK, weight="bold")
ax.text(8.0, 8.28, "8 条线就是 8 个权重（4 个偏置都设成 0，它们的梯度等于传回来的那个数）",
        ha="center", va="center", fontsize=10, color=GREY)

ax.text(0.55, 1.85, "黑字 = 这条线现在的权重       红字 = 这条线这一轮该挪的分量（梯度 ∂L/∂w）",
        ha="left", va="center", fontsize=10, color=INK)
ax.text(0.55, 1.35, "反向就是沿这些线倒着走：一个数被两个神经元用到，它的梯度就要把两边的贡献加起来——"
                    r"$h_1$ 拿到 6×1 + 2×1 = 8，$h_2$ 拿到 6×1 + 2×(−1) = 4。",
        ha="left", va="center", fontsize=10, color=INK)
ax.text(0.55, 0.92, r"更新：w ← w − 0.01 × 红字。例如 $x_1\rightarrow h_1$ 那条线 1 − 0.01×16 = 0.84；"
                    "12 个参数同时改完，损失从 10 掉到 3.29。",
        ha="left", va="center", fontsize=10, color=GREEN)

fig.subplots_adjust(left=0.01, right=0.99, top=0.99, bottom=0.01)
for ext in ("png", "svg"):
    path = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\backprop-2x2." + ext
    fig.savefig(path, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", path)
