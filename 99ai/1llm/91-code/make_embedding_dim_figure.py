# -*- coding: utf-8 -*-
"""维度 d 从哪来：头数 × 每头宽度（堆叠条），以及 d 随参数量的缓慢增长（log-log）"""
import os

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"
INK = "#333333"
GREY = "#8C8C8C"
RED = "#C0392B"
BLUE = "#4C78A8"
GREEN = "#2E8B57"
LIGHT = "#9BB7D4"

# 名称, 层数, 头数, 每头宽度, 总参数(十亿)
DATA = [
    ("GPT-3（175B）", 96, 96, 128, 175),
    ("Llama 3 70B", 80, 64, 128, 70),
    ("Llama 3 8B", 32, 32, 128, 8.0),
    ("GPT-2 XL", 48, 25, 64, 1.5),
    ("Qwen2.5-0.5B", 24, 14, 64, 0.5),
    ("BERT / GPT-2 small", 12, 12, 64, 0.115),
]

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12.8, 4.8))
fig.subplots_adjust(left=0.115, right=0.975, top=0.79, bottom=0.24, wspace=0.24)

# ---------- 左：d = 头数 × 每头宽度，逐头画成小方块 ----------
ys = list(range(len(DATA)))[::-1]
for y, (name, layers, heads, hd, params) in zip(ys, DATA):
    color = RED if hd == 128 else BLUE
    # 画 head 个色块，每个宽 hd
    ax1.barh([y] * heads, [hd] * heads, left=[i * hd for i in range(heads)],
             height=0.52, color=color, alpha=0.55, edgecolor="white", linewidth=0.9)
    ax1.text(heads * hd + 260, y, f"{heads} × {hd} = {heads * hd:,}", va="center",
             fontsize=9.4, color=INK)

ax1.set_yticks(ys)
ax1.set_yticklabels([d[0] for d in DATA], fontsize=10.2)
ax1.set_xlim(0, 15200)
ax1.xaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{int(v):,}"))
ax1.set_xlabel("维度 d（一个小方块 = 一个注意力头）", fontsize=10, color=INK)
ax1.set_title("d 不是自由取的：它等于头数 × 每头宽度", fontsize=11.5, color=INK, pad=9)
ax1.grid(axis="x", color="#EEEEEE", lw=0.8)
ax1.set_axisbelow(True)

# ---------- 右：d 随参数量只缓慢上升 ----------
xs = [d[4] for d in DATA]
yv = [d[2] * d[3] for d in DATA]
ax2.plot(xs, yv, "o", color=BLUE, ms=9, alpha=0.9, zorder=3)

LABELS = [
    ("BERT", 0.115, 768, 12, -15, "center"),
    ("Qwen2.5-0.5B", 0.5, 896, 11, 6, "left"),
    ("GPT-2 XL", 1.5, 1600, 8, 6, "left"),
    ("Llama 3 8B", 8.0, 4096, -9, -6, "right"),
    ("Llama 3 70B", 70, 8192, -9, -13, "right"),
    ("GPT-3", 175, 12288, -9, 5, "right"),
]
for name, x, y, dx, dy, ha in LABELS:
    ax2.annotate(name, xy=(x, y), xytext=(dx, dy), textcoords="offset points",
                 fontsize=8.8, color=GREY, ha=ha, va="center")

# 参考线：d ∝ P^(1/3)
sx = [0.08, 400]
sy = [768 * (p / 0.115) ** (1 / 3) for p in sx]
ax2.plot(sx, sy, ls="--", color=RED, lw=1.4, zorder=2)
ax2.text(0.42, 2500, "d ∝ 参数^(1/3)", fontsize=9.2, color=RED)

ax2.set_xscale("log")
ax2.set_yscale("log")
ax2.set_xlim(0.07, 600)
ax2.set_ylim(560, 24000)
ax2.xaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{v:g}B"))
ax2.yaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{int(v):,}"))
ax2.set_xlabel("模型总参数（log 轴）", fontsize=10, color=INK)
ax2.set_ylabel("维度 d（log 轴）", fontsize=10, color=INK)
ax2.set_title("参数涨 1,500 倍，维度只涨 16 倍", fontsize=11.5, color=INK, pad=9)
ax2.grid(color="#EEEEEE", lw=0.8)
ax2.set_axisbelow(True)

for ax in (ax1, ax2):
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color("#CCCCCC")

fig.suptitle("768 不是随手拍的：维度是头数的乘积，又只随参数量缓慢增长",
             fontsize=14.5, y=0.955, color="#222222")
fig.text(0.5, 0.098,
         "左：红块每头 128 维，蓝块每头 64 维——真实模型里每头宽度只有这两档，真正被调的是头数。",
         ha="center", fontsize=8.8, color=GREY)
fig.text(0.5, 0.032,
         "右：同一条幂律 d ∝ 参数^(1/3) 大致穿过所有点；多出来的参数主要靠“加层”和“加宽 FFN”消化，而不是无限加宽 d。",
         ha="center", fontsize=8.4, color=GREY)

fig.savefig(os.path.join(OUT, "embedding-dim.png"), dpi=150)
fig.savefig(os.path.join(OUT, "embedding-dim.svg"))
print("saved")
