"""生成 03 篇配图：一次前向，把 1.0 切成 75 份。

数据来自 91-code/softmax_next_token.py 的真实输出（第一步，输入"床前明月光，"）。
输出：assets/next-token-dist.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"

data = [
    ("疑", 0.504, "#2b6cb0", True),
    ("照", 0.076, "#a0aec0", False),
    ("。", 0.038, "#cbd5e0", False),
    ("处", 0.033, "#cbd5e0", False),
    ("雨", 0.027, "#cbd5e0", False),
    ("其余 70 个字", 0.322, "#e2e8f0", False),
]

fig, ax = plt.subplots(figsize=(11.6, 5.2), dpi=160)

labels = [d[0] for d in data]
vals = [d[1] for d in data]
colors = [d[2] for d in data]
ys = list(range(len(data)))[::-1]

bars = ax.barh(ys, vals, color=colors, height=0.62, edgecolor="white", linewidth=1.4)
for y, v, lab, hi in zip(ys, vals, labels, [d[3] for d in data]):
    if hi:
        ax.text(v - 0.012, y, f"{v:.3f}", va="center", ha="right",
                fontsize=13, color="white", weight="bold")
    else:
        ax.text(v + 0.008, y, f"{v:.3f}", va="center", ha="left",
                fontsize=10.5, color=GREY)

ax.set_yticks(ys)
ax.set_yticklabels(labels, fontsize=12.5, color=INK)
ax.set_xlim(0, 0.68)
ax.set_xlabel("分到的概率", fontsize=11, color=GREY)
ax.set_xticks([0, 0.1, 0.2, 0.3, 0.4, 0.5])
ax.tick_params(colors=GREY, labelsize=9.5)
for s in ["top", "right"]:
    ax.spines[s].set_visible(False)
for s in ["left", "bottom"]:
    ax.spines[s].set_color("#cbd5e0")
ax.grid(True, axis="x", color="#edf2f7", lw=1.0, zorder=0)
ax.set_axisbelow(True)

ax.axvline(0.5, ls="--", lw=1.4, color="#c53030", alpha=0.55, zorder=1)
ax.text(0.505, -0.72, "0.5", fontsize=9, color="#c53030", alpha=0.85)

ax.annotate("挑它", xy=(0.512, 5), xytext=(0.565, 5),
            fontsize=12.5, color="#2b6cb0", weight="bold", va="center",
            arrowprops=dict(arrowstyle="-|>", color="#2b6cb0", lw=1.6))

ax.set_title("一次前向 = 把 1.0 切成 75 份，只看最后一个位置（输入：床前明月光，）",
             fontsize=13.5, color=INK, weight="bold", pad=14)

fig.text(0.5, 0.015,
         "六个数加起来正好 1.000（0.504+0.076+0.038+0.033+0.027+0.322）。虚线 0.5 只是参考：挑字用的是 argmax，并不要求过半，只要比别的都大就行。",
         ha="center", fontsize=9.2, color="#718096")

plt.tight_layout(rect=(0, 0.05, 1, 1))
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\next-token-dist.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\next-token-dist.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/next-token-dist.png")
