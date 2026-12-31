"""10-llm-basics/03 第二步配图：把“预测下一个词”落成一台机器的装置图。

进料 = 一段上文（n 个 token）；机器 = 语言模型（一个函数，参数 1.24 亿，GPT-2 small）；
出料 = 词表上一排 50257 个概率（和为 1）。
两侧注明这台机器不负责的两件事：不选词（采样的事）、不算整句概率（乘出来的事）。
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Rectangle, FancyArrowPatch

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-device"

BLUE = "#2b6cb0"
GREY = "#4a5568"
ORANGE = "#c05621"
GREEN = "#2f855a"

fig = plt.figure(figsize=(13.0, 6.4))
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, 100)
ax.set_ylim(0, 100)
ax.axis("off")


def arrow(x1, y1, x2, y2, color=GREY, lw=2.0):
    ax.add_patch(FancyArrowPatch((x1, y1), (x2, y2), arrowstyle="-|>",
                                 mutation_scale=18, lw=lw, color=color, zorder=4))


ax.text(2, 94, "第二步：把“预测下一个词”落成一台机器", fontsize=15.5,
        color=BLUE, weight="bold")

# ── 进料：上文 ──
ax.text(3, 86, "进料：一段上文", fontsize=12.5, color="#1a202c", weight="bold")
ax.text(3, 80, "n 个 token，每个变成一个 768 维向量", fontsize=10.5, color=GREY)

for i, t in enumerate(["床", "前", "明", "月"]):
    ax.add_patch(FancyBboxPatch((3 + i * 6.0, 56), 5.2, 8.0,
                                boxstyle="round,pad=0.4,rounding_size=1.2",
                                fc="#ebf8ff", ec=BLUE, lw=1.6, zorder=3))
    ax.text(5.6 + i * 6.0, 60.0, t, ha="center", va="center", fontsize=15)

ax.text(3, 49.5, "n = 4 只是示意；真实可以是 2048", fontsize=10, color=GREY)

arrow(27.5, 60.0, 32.0, 60.0)

# ── 机器本体 ──
ax.text(45, 84, "输入输出是固定的：换模型只换里面的零件", ha="center",
        fontsize=11.5, color=ORANGE, weight="bold")

ax.add_patch(FancyBboxPatch((32, 34), 26, 40,
                            boxstyle="round,pad=0.5,rounding_size=1.8",
                            fc="#bee3f8", ec=BLUE, lw=2.2, zorder=3))
ax.text(45, 67.0, "语言模型", ha="center", fontsize=15, weight="bold")
ax.text(45, 59.5, "一个函数", ha="center", fontsize=12)
ax.text(45, 53.0, "参数 1.24 亿个", ha="center", fontsize=12)
ax.text(45, 47.0, "（GPT-2 small）", ha="center", fontsize=10.5, color=GREY)
ax.text(45, 39.5, "内部怎么算 → 阶段 3", ha="center", fontsize=10.5,
        color=GREY, style="italic")

arrow(58.5, 60.0, 63.0, 60.0)

# ── 出料：一排概率 ──
ax.text(64, 86, "出料：词表上的一排概率", fontsize=12.5, color="#1a202c",
        weight="bold")
ax.text(64, 80, "50257 个数，加起来 = 1.000", fontsize=10.5, color=GREY)

vals = [0.50, 0.15, 0.07, 0.05, 0.03]
for i, v in enumerate(vals):
    h = v * 62
    ax.add_patch(Rectangle((64 + i * 5.4, 44), 4.2, max(h, 0.8), fc="#fbd38d",
                           ec="#b7791f", lw=1.0, zorder=3))
ax.text(64, 40.0, "最高的一根约 0.50；剩下 50252 个 token 合起来约 0.20",
        fontsize=10, color=GREY)
ax.text(64, 35.5, "它只负责摆出这一排，不负责挑", fontsize=10, color=GREY)

# ── 底部：它不负责的两件事 ──
ax.add_patch(FancyBboxPatch((3, 13), 43, 15,
                            boxstyle="round,pad=0.5,rounding_size=1.4",
                            fc="#fffaf0", ec=ORANGE, lw=1.6, zorder=3))
ax.text(4.5, 23.5, "① 它不选词", fontsize=12, color=ORANGE, weight="bold")
ax.text(4.5, 18.0, "从这一排里抽哪个，是采样策略的事", fontsize=10.5,
        color="#1a202c")

ax.add_patch(FancyBboxPatch((52, 13), 45, 15,
                            boxstyle="round,pad=0.5,rounding_size=1.4",
                            fc="#f0fff4", ec=GREEN, lw=1.6, zorder=3))
ax.text(53.5, 23.5, "② 它不算整句话的概率", fontsize=12, color=GREEN,
        weight="bold")
ax.text(53.5, 18.0, "把每个位置的概率乘起来才是（3.3 讲）", fontsize=10.5,
        color="#1a202c")

ax.plot([2, 98], [31.0, 31.0], ls=(0, (4, 3)), lw=1.0, color="#cbd5e0")

fig.savefig(OUT + ".png", dpi=170, facecolor="white")
fig.savefig(OUT + ".svg", facecolor="white")

print("参数 124409088 即 1.24 亿")
print("图示概率前五之和 =", round(sum(vals), 3), "其余约 0.20，合计 1.000")
print("saved:", OUT)
