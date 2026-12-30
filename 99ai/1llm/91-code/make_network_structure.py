"""生成 05 篇的“神经网络长什么样”结构图：1024 → 256 → 75。

节点 + 连线画法（不是流程管道），每层标形状与参数量。

输出：assets/network-structure.png / .svg
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Circle, FancyBboxPatch, FancyArrowPatch

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"
LINE = "#cbd5e0"

BLUE, ORANGE, RED = "#2b6cb0", "#b7791f", "#c53030"

fig, ax = plt.subplots(figsize=(15, 7.2), dpi=160)
ax.set_xlim(0, 15)
ax.set_ylim(0, 7.2)
ax.axis("off")

ax.text(7.5, 6.92, "函数一长什么样：1024 个数 → 256 个神经元 → 75 个分数", ha="center", va="center",
        fontsize=18, color=INK, weight="bold")
ax.text(7.5, 6.50, "三层：一层查表、一层加工、一层打分。每层的每个数都连到下一层的每个神经元，这叫“全连接”",
        ha="center", va="center", fontsize=10.5, color=GREY)

x_in, x_hid, x_out = 4.1, 7.9, 11.4
cy = 4.05

y_in = [cy - 1.32 + i * 0.44 for i in range(7)]
y_hid = [cy - 1.25 + i * 0.50 for i in range(6)]
y_out = [cy - 1.20 + i * 0.60 for i in range(5)]

# 全连接线
for yi in y_in:
    for yh in y_hid:
        ax.plot([x_in, x_hid], [yi, yh], color=LINE, lw=0.55, zorder=1)
for yh in y_hid:
    for yo in y_out:
        ax.plot([x_hid, x_out], [yh, yo], color=LINE, lw=0.55, zorder=1)

# 节点
for yi in y_in:
    ax.add_patch(Circle((x_in, yi), 0.10, facecolor="#ebf4ff", edgecolor=BLUE, lw=1.4, zorder=3))
for yh in y_hid:
    ax.add_patch(Circle((x_hid, yh), 0.13, facecolor="#fffaf0", edgecolor=ORANGE, lw=1.6, zorder=3))
for yo in y_out:
    ax.add_patch(Circle((x_out, yo), 0.13, facecolor="#fff5f5", edgecolor=RED, lw=1.6, zorder=3))

# 列名
ax.text(x_in, 5.75, "输入", ha="center", va="center", fontsize=14, color=BLUE, weight="bold")
ax.text(x_hid, 5.75, "第一层（隐藏层）", ha="center", va="center", fontsize=14, color=ORANGE, weight="bold")
ax.text(x_out, 5.75, "输出层", ha="center", va="center", fontsize=14, color=RED, weight="bold")

# 每列的形状与参数
ax.text(x_in, 2.42, "1024 个数\n= 16 个位置 × 64 维", ha="center", va="top", fontsize=9.2,
        color=INK, linespacing=1.5)
ax.text(x_in, 1.62, "参数 4,800", ha="center", va="top", fontsize=10, color=BLUE, weight="bold")

ax.text(x_hid, 2.42, "256 个神经元\n每个接 1024 个权重 + 1 个偏置\n过 ReLU：负数归零",
        ha="center", va="top", fontsize=9.2, color=INK, linespacing=1.5)
ax.text(x_hid, 1.62, "参数 262,400", ha="center", va="top", fontsize=10, color=ORANGE, weight="bold")

ax.text(x_out, 2.42, "75 个神经元\n每个接 256 个权重 + 1 个偏置\n不过激活",
        ha="center", va="top", fontsize=9.2, color=INK, linespacing=1.5)
ax.text(x_out, 1.62, "参数 19,275", ha="center", va="top", fontsize=10, color=RED, weight="bold")

ax.text(x_out, 5.75 - 0.45, "", ha="center")

# 左侧：输入怎么来的
box = FancyBboxPatch((0.35, 3.15), 2.55, 1.95,
                     boxstyle="round,pad=0.07,rounding_size=0.12",
                     linewidth=1.4, edgecolor="#718096", facecolor="#f7fafc", zorder=2)
ax.add_patch(box)
ax.text(1.62, 4.80, "输入是 16 个位置", ha="center", va="center", fontsize=9.6, color=INK, weight="bold")
ax.text(1.62, 4.22, "“床前明月光，”6 个字\n＋10 个换行补齐\n每个字查一行 64 维向量\n首尾接成 1024 个数",
        ha="center", va="center", fontsize=8.4, color=GREY, linespacing=1.6)
ax.add_patch(FancyArrowPatch((2.95, 4.05), (3.85, 4.05), arrowstyle="-|>",
                             mutation_scale=14, color="#a0aec0", lw=1.6, zorder=3))

# 右侧：出去的 75 个数
ax.text(13.15, 4.05, "75 个分数（logits）\n每个候选字一个\n\n后面接 softmax、\n交叉熵，得到 0.686",
        ha="center", va="center", fontsize=9.0, color=GREY, linespacing=1.7)
ax.add_patch(FancyArrowPatch((11.75, 4.05), (12.35, 4.05), arrowstyle="-|>",
                             mutation_scale=13, color="#a0aec0", lw=1.5, zorder=3))

# 底部一句话：读图的规矩
ax.text(7.5, 0.95, "读图规矩：一条线 = 一个权重。“全连接”就是上一层每个数都连到下一层每个神经元，"
                  "所以权重总数 = 上一层个数 × 这一层神经元个数。",
        ha="center", va="center", fontsize=9.8, color=INK)
ax.text(7.5, 0.48, "图上每层只画了几个圆点作代表，实际是 1024 / 256 / 75 个；三条参数加起来 = 286,475",
        ha="center", va="center", fontsize=9.2, color="#718096")

plt.tight_layout()
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\network-structure.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\network-structure.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/network-structure.png")
