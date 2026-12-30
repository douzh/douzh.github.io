"""生成知识库总览图：一条链，从特征到修正。

输出：assets/overview-chain.png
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
fig, ax = plt.subplots(figsize=(15, 6.2), dpi=160)
ax.set_xlim(0, 15)
ax.set_ylim(0, 6.2)
ax.axis("off")

ax.text(7.5, 5.75, "一条链：模型到底在做什么", ha="center", va="center",
        fontsize=19, color=INK, weight="bold")
ax.text(7.5, 5.2, "把东西变成特征 → 在特征里比较 → 预测 → 衡量错误 → 修正",
        ha="center", va="center", fontsize=11.5, color=GREY)

STEPS = [
    ("特征", "向量", "01", "#2b6cb0", "#ebf4ff",
     "把东西压成一串\n可比较的数字"),
    ("相似", "内积 · 余弦", "02", "#2f855a", "#f0fff4",
     "两串数字有多像\n看方向和长度"),
    ("预测", "softmax", "03", "#b7791f", "#fffaf0",
     "在候选集合上\n分配概率"),
    ("损失", "交叉熵", "04", "#c53030", "#fff5f5",
     "把错得多离谱\n压成一个数"),
    ("修正", "梯度 · 反传", "05 06", "#6b46c1", "#faf5ff",
     "每个参数往哪调\n能让损失变小"),
]

n = len(STEPS)
box_w, box_h, gap = 2.45, 2.05, 0.42
total = n * box_w + (n - 1) * gap
start = (15 - total) / 2
cy = 2.95

for i, (name, tool, num, color, fill, desc) in enumerate(STEPS):
    cx = start + box_w / 2 + i * (box_w + gap)
    ax.add_patch(FancyBboxPatch((cx - box_w / 2, cy - box_h / 2), box_w, box_h,
                                boxstyle="round,pad=0.06,rounding_size=0.16",
                                linewidth=2.0, edgecolor=color, facecolor=fill, zorder=3))
    # 编号圆点
    ax.add_patch(Circle((cx - box_w / 2 + 0.3, cy + box_h / 2 - 0.12), 0.26,
                        facecolor=color, edgecolor="none", zorder=4))
    ax.text(cx - box_w / 2 + 0.3, cy + box_h / 2 - 0.12, num, ha="center", va="center",
            fontsize=8.5, color="white", zorder=5, weight="bold")
    ax.text(cx, cy + 0.42, name, ha="center", va="center", fontsize=17, color=color,
            weight="bold", zorder=4)
    ax.text(cx, cy - 0.03, tool, ha="center", va="center", fontsize=9, color=GREY, zorder=4)
    ax.text(cx, cy - 0.72, desc, ha="center", va="center", fontsize=8.6, color=INK,
            linespacing=1.5, zorder=4)
    if i < n - 1:
        ax.annotate("", xy=(cx + box_w / 2 + gap - 0.06, cy), xytext=(cx + box_w / 2 + 0.06, cy),
                    arrowprops=dict(arrowstyle="-|>", color="#a0aec0", lw=2.0), zorder=2)

ax.text(7.5, 1.35, "工具是为本质服务的：记住“内积”没用，明白“两样东西有多像”才有用",
        ha="center", va="center", fontsize=11, color=GREY)
ax.text(7.5, 0.82, "这条链再往后：把多层叠起来（07 组合）→ 判断学到的是规律还是背下的数据（08 泛化）",
        ha="center", va="center", fontsize=9.5, color="#718096")

plt.tight_layout()
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\overview-chain.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\overview-chain.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/overview-chain.png")
