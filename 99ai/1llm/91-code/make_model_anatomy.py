"""生成 05 篇的“函数一内部”图：从 16 个字到 75 个分数。

四步数据流 + 每步参数量 + 反向箭头，回答“logits 之前到底是什么”。

输出：assets/model-anatomy.png / .svg
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Circle

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"
RED = "#c53030"

fig, ax = plt.subplots(figsize=(15, 5.8), dpi=160)
ax.set_xlim(0, 15)
ax.set_ylim(0, 5.8)
ax.axis("off")

ax.text(7.5, 5.45, "函数一里面：从 16 个字到 75 个分数", ha="center", va="center",
        fontsize=19, color=INK, weight="bold")
ax.text(7.5, 4.98, "03 篇那个小模型，28.6 万个参数就分布在这四步里",
        ha="center", va="center", fontsize=11.5, color=GREY)
ax.text(7.5, 4.58, "输入：“床前明月光，”＋10 个换行补齐 = 16 个位置",
        ha="center", va="center", fontsize=10, color="#718096")

STEPS = [
    ("查表", "75 × 64 的一张表", "4,800", "#2b6cb0", "#ebf4ff",
     "16 个字各取一行\n得到 16 个 64 维向量"),
    ("拼接", "16 × 64 = 1024", "0", "#718096", "#f7fafc",
     "16 个向量首尾接上\n不涉及任何参数"),
    ("第一层", "1024 → 256", "262,400", "#b7791f", "#fffaf0",
     "矩阵乘 + 加偏置\n再把负数归零（ReLU）"),
    ("输出层", "256 → 75", "19,275", "#c53030", "#fff5f5",
     "矩阵乘 + 加偏置\n得到 75 个 logits"),
]

n = len(STEPS)
box_w, box_h, gap = 2.6, 2.1, 0.5
total = n * box_w + (n - 1) * gap
start = (15 - total) / 2
cy = 3.2

for i, (name, shape, params, color, fill, desc) in enumerate(STEPS):
    cx = start + box_w / 2 + i * (box_w + gap)
    ax.add_patch(FancyBboxPatch((cx - box_w / 2, cy - box_h / 2), box_w, box_h,
                                boxstyle="round,pad=0.06,rounding_size=0.16",
                                linewidth=2.0, edgecolor=color, facecolor=fill, zorder=3))
    ax.add_patch(Circle((cx - box_w / 2 + 0.34, cy + box_h / 2 - 0.18), 0.24,
                        facecolor=color, edgecolor="none", zorder=4))
    ax.text(cx - box_w / 2 + 0.34, cy + box_h / 2 - 0.18, f"{i + 1}", ha="center", va="center",
            fontsize=9, color="white", zorder=5, weight="bold")

    ax.text(cx, cy + 0.62, name, ha="center", va="center", fontsize=16, color=color,
            weight="bold", zorder=4)
    ax.text(cx, cy + 0.22, shape, ha="center", va="center", fontsize=9.5, color=GREY, zorder=4)
    ax.text(cx, cy - 0.22, f"参数 {params}", ha="center", va="center", fontsize=11.5, color=color,
            weight="bold", zorder=4)
    ax.text(cx, cy - 0.74, desc, ha="center", va="center", fontsize=8.6, color=INK,
            linespacing=1.5, zorder=4)

    if i < n - 1:
        ax.annotate("", xy=(cx + box_w / 2 + gap - 0.08, cy), xytext=(cx + box_w / 2 + 0.08, cy),
                    arrowprops=dict(arrowstyle="-|>", color="#a0aec0", lw=2.0), zorder=2)

# 反向箭头（放在方块下方，避免压边框）
ax.annotate("", xy=(start + 0.15, 1.78), xytext=(start + total - 0.15, 1.78),
            arrowprops=dict(arrowstyle="-|>", color=RED, lw=2.0,
                            linestyle=(0, (6, 4))), zorder=2)
ax.text(7.5, 1.38, "反向：从损失出发倒着走，每经过一层乘一次这一层前向时的局部导数",
        ha="center", va="center", fontsize=10.5, color=RED)

ax.text(start, 0.92, "第 ④ 步往后：75 个 logits → softmax → 概率 → 交叉熵 → 损失 0.686",
        ha="left", va="center", fontsize=9.6, color="#718096")
ax.text(start + total, 0.92, "合计 286,475", ha="right", va="center",
        fontsize=11.5, color=INK, weight="bold")

ax.text(7.5, 0.40, "参数几乎全堆在矩阵里：中间那一层独占 262,400，是查表部分的 55 倍",
        ha="center", va="center", fontsize=9.5, color="#718096")

plt.tight_layout()
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\model-anatomy.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\model-anatomy.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/model-anatomy.png")
