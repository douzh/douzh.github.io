"""生成 04 篇配图：损失曲线 -ln(p)，标出真实点。

输出：assets/loss-curve.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.ticker import FuncFormatter

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"
RED = "#c53030"
BLUE = "#2b6cb0"

fig, ax = plt.subplots(figsize=(11.2, 5.8), dpi=160)

p = np.logspace(np.log10(0.008), 0, 400)
loss = -np.log(p)
ax.plot(p, loss, color=RED, lw=2.6, zorder=3)

pts = [
    (0.504, 0.686, "“疑” 0.504 → 0.686", (-118, 58), BLUE),
    (0.1, 2.302, "0.1 → 2.30", (12, 14), GREY),
    (0.01, 4.605, "0.01 → 4.61", (14, 8), GREY),
]
for px, py, txt, off, c in pts:
    big = c == BLUE
    ax.scatter([px], [py], s=170 if big else 95, color=c, zorder=5,
               edgecolor="white", linewidth=2)
    ax.annotate(txt, (px, py), xytext=off, textcoords="offset points",
                fontsize=11 if big else 10, color=c,
                weight="bold" if big else "normal", zorder=6)

# 霜：单独引一条线到左上空白处
ax.scatter([0.727], [0.319], s=95, color=GREY, zorder=5,
           edgecolor="white", linewidth=2)
ax.annotate("“霜” 0.727 → 0.319", xy=(0.727, 0.319), xytext=(0.26, 1.55),
            textcoords="data", fontsize=10, color=GREY, zorder=6,
            arrowprops=dict(arrowstyle="-", color="#a0aec0", lw=1.0,
                            connectionstyle="arc3,rad=-0.15"))

ax.set_xscale("log")
ax.set_xlim(0.008, 1.0)
ax.set_ylim(0, 7.2)
ax.set_xlabel("模型给正确答案的概率 p（对数刻度）", fontsize=11, color=GREY, labelpad=6)
ax.set_ylabel("损失 −ln p", fontsize=11, color=GREY, labelpad=6)
ax.xaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{v:g}"))
ax.set_xticks([0.01, 0.05, 0.1, 0.5, 1.0])
ax.tick_params(colors=GREY, labelsize=10)
for s in ["top", "right"]:
    ax.spines[s].set_visible(False)
for s in ["left", "bottom"]:
    ax.spines[s].set_color("#cbd5e0")
ax.grid(True, which="major", color="#edf2f7", lw=1.0, zorder=0)
ax.set_axisbelow(True)

ax.axvline(0.5, ls="--", lw=1.3, color="#a0aec0", zorder=1)
ax.text(0.512, 6.75, "p = 0.5（一半一半）", fontsize=9, color="#718096")

ax.set_title("损失 = −ln（模型给正确答案的概率）", fontsize=14, color=INK,
             weight="bold", pad=14)
ax.text(0.008, 7.05, "对数横轴下是一条直线：概率每降 10 倍，损失固定加 2.30（ln10）",
        fontsize=10.5, color=GREY)

plt.tight_layout()
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\loss-curve.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\loss-curve.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/loss-curve.png")
