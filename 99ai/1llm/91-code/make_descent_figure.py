"""生成 06 篇配图：梯度下降在 w² 上的前五步。

输出：assets/descent-walk.png
"""

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

INK = "#1a202c"
GREY = "#4a5568"
BLUE = "#2b6cb0"
GREEN = "#2f855a"

fig, ax = plt.subplots(figsize=(11.0, 5.8), dpi=160)

w = np.linspace(0, 4.3, 400)
ax.plot(w, w ** 2, color="#a0aec0", lw=2.2, zorder=2, label="损失 $f(w)=w^2$")

pts = [4.0, 3.2, 2.56, 2.048, 1.638]
labels = ["① 4.00（起点）", "② 3.20", "③ 2.56", "④ 2.05", "⑤ 1.64"]
offsets = [(8, 10), (10, 12), (10, 12), (10, 12), (-6, -22)]
for i, x in enumerate(pts):
    y = x * x
    ax.scatter([x], [y], s=150 if i == 0 else 90,
               color=BLUE if i == 0 else GREEN, zorder=5,
               edgecolor="white", linewidth=1.8)
    ax.annotate(labels[i], (x, y), xytext=offsets[i], textcoords="offset points",
                fontsize=10, color=INK if i == 0 else GREY)

ax.scatter([0], [0], s=70, color="#c53030", zorder=5)
ax.text(0.12, 0.55, "谷底 w=0", fontsize=10, color="#c53030")

ax.annotate("第一步最大，越靠近谷底越小\n（坡度越平，梯度越小）",
            xy=(2.7, 7.3), xytext=(1.05, 12.4), fontsize=10, color=GREY,
            arrowprops=dict(arrowstyle="-|>", color="#cbd5e0", lw=1.2))

ax.set_xlim(0, 4.35)
ax.set_ylim(0, 18)
ax.set_xlabel("参数 w", fontsize=11, color=GREY)
ax.set_ylabel("损失 f(w)", fontsize=11, color=GREY)
ax.set_xticks([0, 1, 2, 3, 4])
ax.tick_params(colors=GREY, labelsize=10)
for s in ["top", "right"]:
    ax.spines[s].set_visible(False)
for s in ["left", "bottom"]:
    ax.spines[s].set_color("#cbd5e0")
ax.grid(True, color="#edf2f7", lw=1.0, zorder=0)
ax.set_axisbelow(True)

ax.set_title("梯度下降：从 w=4 出发，学习率 0.1，五步滑到谷底附近",
             fontsize=13.5, color=INK, weight="bold", pad=14)

fig.text(0.5, 0.01,
         "真实模型的“山”有 28.6 万个横轴（每个参数一根），画不出来；这条一维抛物线只是让你看清“步子越来越小”这件事。",
         ha="center", fontsize=9.2, color="#718096")

plt.tight_layout(rect=(0, 0.04, 1, 1))
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\descent-walk.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\descent-walk.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/descent-walk.png")
