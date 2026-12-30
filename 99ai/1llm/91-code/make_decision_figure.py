"""生成 07 篇配图：一层只能画直线，多层能画曲线。

示意图（同心圆两类点）：直线切不开，圆能切开。
输出：assets/decision-boundary.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

rng = np.random.default_rng(7)
INK = "#1a202c"
GREY = "#4a5568"
BLUE = "#2b6cb0"
RED = "#c53030"

n = 90
th_in = rng.uniform(0, 2 * np.pi, n)
r_in = 0.30 + rng.normal(0, 0.055, n)
th_out = rng.uniform(0, 2 * np.pi, n)
r_out = 0.95 + rng.normal(0, 0.06, n)

x_in, y_in = r_in * np.cos(th_in), r_in * np.sin(th_in)
x_out, y_out = r_out * np.cos(th_out), r_out * np.sin(th_out)

fig, axes = plt.subplots(1, 2, figsize=(12.4, 5.9), dpi=160)

for ax, mode in zip(axes, ["line", "curve"]):
    ax.set_xlim(-1.35, 1.35)
    ax.set_ylim(-1.35, 1.35)
    ax.set_aspect("equal")
    ax.scatter(x_in, y_in, s=26, color=BLUE, alpha=0.85, zorder=3, label="里圈一类")
    ax.scatter(x_out, y_out, s=26, color=RED, alpha=0.85, zorder=3, label="外圈另一类")
    ax.set_xticks([])
    ax.set_yticks([])
    for s in ax.spines.values():
        s.set_color("#cbd5e0")
    ax.grid(True, color="#f1f5f9", lw=0.9, zorder=0)
    ax.set_axisbelow(True)

    if mode == "line":
        xs = np.linspace(-1.35, 1.35, 10)
        ax.plot(xs, 0.15 + 0.52 * xs, color="#2f855a", lw=2.6, zorder=4)
        ax.text(-1.28, 1.12, "① 一层：只能画一条直线", fontsize=12.5,
                color=INK, weight="bold", zorder=6,
                bbox=dict(facecolor="white", edgecolor="none", alpha=0.85, pad=3))
        ax.text(-1.28, -1.26, "这条线两边都同时有里圈和外圈的点\n→ 无论怎么摆，都切不开",
                fontsize=9.6, color=GREY, linespacing=1.6, zorder=6,
                bbox=dict(facecolor="white", edgecolor="none", alpha=0.85, pad=3))
    else:
        th = np.linspace(0, 2 * np.pi, 300)
        ax.plot(0.62 * np.cos(th), 0.62 * np.sin(th), color="#2f855a", lw=2.6, zorder=4)
        ax.text(-1.28, 1.12, "② 两层：边界可以是弯的", fontsize=12.5,
                color=INK, weight="bold", zorder=6,
                bbox=dict(facecolor="white", edgecolor="none", alpha=0.85, pad=3))
        ax.text(-1.28, -1.26, "第一个神经元只画直线，第二个神经元把\n这些直线拼起来 → 能围出一个圈",
                fontsize=9.6, color=GREY, linespacing=1.6, zorder=6,
                bbox=dict(facecolor="white", edgecolor="none", alpha=0.85, pad=3))

axes[0].legend(loc="upper right", fontsize=8.6, frameon=False,
               markerscale=1.2, handletextpad=0.4)

fig.suptitle("同样的数据，为什么必须叠第二层", fontsize=15, color=INK,
             weight="bold", y=0.99)

fig.text(0.5, 0.015,
         "示意图：两类点按半径分布，靠半径区分，不靠方向。这是“非线性可分”的最小例子——真实任务里的边界有几十万个方向，道理一样。",
         ha="center", fontsize=9.2, color="#718096")

plt.tight_layout(rect=(0, 0.04, 1, 0.95))
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\decision-boundary.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\decision-boundary.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/decision-boundary.png")
