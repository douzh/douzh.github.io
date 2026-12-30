"""生成 01 篇配图：东西 → 特征 → 空间里的点。

输出：assets/feature-space.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"
BLUE = "#2b6cb0"
GREEN = "#2f855a"
RED = "#c53030"

fig = plt.figure(figsize=(13.6, 6.0), dpi=160)
gs = fig.add_gridspec(1, 2, width_ratios=[1.0, 1.12], wspace=0.08)

# ---------- 左：三个东西 + 它们的清单 ----------
axl = fig.add_subplot(gs[0, 0])
axl.set_xlim(0, 10)
axl.set_ylim(0, 10)
axl.axis("off")

axl.text(5, 9.6, "东西没法直接算", ha="center", fontsize=13.5, color=INK, weight="bold")
axl.text(5, 9.05, "先挑几个“可比较的侧面”，打成分数", ha="center", fontsize=10, color=GREY)
axl.text(5, 8.45, "（三个数依次是：毛茸茸、会叫、可爱）", ha="center", fontsize=8.6, color="#718096")

rows = [
    ("猫", [8, 3, 9], 7.0, "#ebf4ff", BLUE),
    ("狗", [7, 5, 6], 5.1, "#f0fff4", GREEN),
    ("汽车", [1, 8, 1], 3.2, "#fff5f5", RED),
]
for name, vec, y, fill, color in rows:
    axl.add_patch(FancyBboxPatch((0.5, y - 0.72), 8.4, 1.44,
                                 boxstyle="round,pad=0.04,rounding_size=0.12",
                                 linewidth=1.8, edgecolor=color, facecolor=fill))
    axl.text(1.6, y, name, ha="center", va="center", fontsize=14, color=color, weight="bold")
    axl.text(5.2, y, "[ " + ", ".join(str(v) for v in vec) + " ]",
             ha="center", va="center", fontsize=13, color=INK, family="DejaVu Sans")

axl.annotate("", xy=(9.7, 5.1), xytext=(9.0, 5.1),
             arrowprops=dict(arrowstyle="-|>", lw=2.6, color="#a0aec0"))

axl.text(5, 1.55, "这串数字不是手填的说明，而是模型眼里这个东西的“坐标”",
         ha="center", fontsize=9.2, color="#718096")

# ---------- 右：散点空间 ----------
axr = fig.add_subplot(gs[0, 1])
axr.set_xlim(-0.4, 10.6)
axr.set_ylim(-0.4, 10.6)
axr.set_xlabel("毛茸茸程度 →", fontsize=11, color=GREY, labelpad=2)
axr.set_ylabel("可爱程度 →", fontsize=11, color=GREY, labelpad=2)
axr.set_xticks(range(0, 11, 2))
axr.set_yticks(range(0, 11, 2))
axr.tick_params(colors=GREY, labelsize=9)
for s in ["top", "right"]:
    axr.spines[s].set_visible(False)
for s in ["left", "bottom"]:
    axr.spines[s].set_color("#cbd5e0")
axr.grid(True, color="#edf2f7", lw=1.0, zorder=0)

pts = {"猫": (8, 9, BLUE), "狗": (7, 6, GREEN), "汽车": (1, 1, RED)}
for name, (x, y, c) in pts.items():
    axr.scatter([x], [y], s=250, color=c, zorder=4, edgecolor="white", linewidth=2)
    axr.annotate(name, (x, y), xytext=(11, 11), textcoords="offset points",
                 fontsize=12.5, color=c, weight="bold", zorder=5)

axr.plot([8, 7], [9, 6], "--", color=GREEN, lw=1.8, alpha=0.75, zorder=3)
axr.annotate("挨得近 → 像", xy=(7.35, 7.35), xytext=(8.95, 7.95),
             fontsize=10, color=GREEN,
             arrowprops=dict(arrowstyle="-", color=GREEN, lw=1.0, alpha=0.7))

axr.plot([8, 1], [9, 1], ":", color=RED, lw=1.8, alpha=0.7, zorder=3)
axr.annotate("离得远 → 不像", xy=(4.6, 5.1), xytext=(2.9, 7.0),
             fontsize=10, color=RED,
             arrowprops=dict(arrowstyle="-", color=RED, lw=1.0, alpha=0.7))

axr.set_title("同一个空间里，特征变成位置", fontsize=13.5, color=INK,
              weight="bold", pad=10)

axr.text(-0.35, -1.75,
         "这张图只画了 3 个维度里的 2 个；真实模型的向量有 768 个维度，画不出来，但“离得近就是像”的道理完全一样",
         fontsize=9.2, color="#718096", ha="left")

plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\feature-space.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\feature-space.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/feature-space.png")
