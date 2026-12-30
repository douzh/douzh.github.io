# -*- coding: utf-8 -*-
"""10-llm-basics/03 两张配图：
A. position-permute：注意力是置换等变的，换顺序只是把结果也换顺序
B. position-rope：按位置旋转，内积只剩相对距离（q=[1,0] 在 m=3, k=[1,0] 在 n=1, θ=30°）
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import Circle, FancyArrowPatch, Arc

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, GREEN, RED = "#2b6cb0", "#c05621", "#2f855a", "#c53030"

# ================= A. 置换等变 =================
figA, axes = plt.subplots(1, 2, figsize=(13.4, 4.9))
cases = [
    (["猫", "追", "狗"], ["a", "b", "c"], "输入 [猫, 追, 狗] → 输出 [a, b, c]"),
    (["狗", "追", "猫"], ["c", "b", "a"], "输入 [狗, 追, 猫] → 输出 [c, b, a]"),
]
colors = {"猫": BLUE, "狗": GREEN, "追": ORANGE, "a": BLUE, "b": ORANGE, "c": GREEN}

for ax, (top, bottom, title) in zip(axes, cases):
    ax.set_xlim(-0.6, 10.6)
    ax.set_ylim(-0.4, 10.2)
    ax.axis("off")
    xs = [1.5, 5.0, 8.5]
    yt, yb = 7.4, 3.0

    for i, w in enumerate(top):
        ax.add_patch(Circle((xs[i], yt), 0.92, fc="white", ec=colors[w], lw=2.2, zorder=3))
        ax.text(xs[i], yt, w, ha="center", va="center", fontsize=13, color=colors[w], zorder=4)
    for i, w in enumerate(bottom):
        ax.add_patch(Circle((xs[i], yb), 0.92, fc="white", ec=colors[w], lw=2.2, zorder=3))
        ax.text(xs[i], yb, w, ha="center", va="center", fontsize=13, color=colors[w], zorder=4)

    # 同一向量连到同一结果
    pos = {w: xs[i] for i, w in enumerate(top)}
    for i, w in enumerate(bottom):          # bottom 的第 i 个其实是 top 里某个词的结果
        pass
    mapping = {"a": "猫", "b": "追", "c": "狗"}
    for i, out in enumerate(bottom):
        src = mapping[out]
        ax.plot([pos[src], xs[i]], [yt - 1.0, yb + 1.0], color=colors[out], lw=1.4,
                alpha=0.55, zorder=1)

    ax.text(5.0, 9.65, title, ha="center", va="center", fontsize=11.3, color=INK)
    for i in range(3):
        ax.text(xs[i], yt + 1.22, f"第 {i+1} 位", ha="center", va="center",
                fontsize=9.2, color=GREY)
        ax.text(xs[i], yb - 1.22, f"第 {i+1} 位", ha="center", va="center",
                fontsize=9.2, color=GREY)

figA.subplots_adjust(top=0.82, bottom=0.26, left=0.02, right=0.98)
figA.text(0.5, 0.94, "注意力是置换等变的：换一下输入顺序，输出只是跟着换顺序",
          ha="center", fontsize=15, color=INK, weight="bold")
figA.text(0.5, 0.135, "每个向量自己的数字一个都没变——所以模型分不清“猫追狗”和“狗追猫”。",
          ha="center", fontsize=11, color=INK)
figA.text(0.5, 0.055, "语言必须先外挂一个“时间戳”，注意力才可能知道谁在前。",
          ha="center", fontsize=10, color=GREY)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\position-permute." + ext
    figA.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= B. RoPE =================
theta_deg, m, n = 30.0, 3, 1
ang_q = np.deg2rad(m * theta_deg)     # 90°
ang_k = np.deg2rad(n * theta_deg)     # 30°

figB, ax = plt.subplots(figsize=(8.2, 7.0))
ax.set_xlim(-1.30, 1.62)
ax.set_ylim(-1.30, 1.32)
ax.set_aspect("equal")
ax.axis("off")

ax.add_patch(Circle((0, 0), 1.0, fc="none", ec="#cbd5e0", lw=1.4, ls="--"))
ax.plot([-1.2, 1.2], [0, 0], color="#e2e8f0", lw=1.0)
ax.plot([0, 0], [-1.1, 1.1], color="#e2e8f0", lw=1.0)

# 旋转前（虚线）
ax.add_patch(FancyArrowPatch((0, 0), (1.0, 0), arrowstyle="-|>", mutation_scale=13,
                             color="#a0aec0", lw=1.3, ls="--"))
ax.text(1.02, 0.03, "旋转前 [1, 0]", fontsize=9.6, color=GREY)

# q 在 90°
qx, qy = np.cos(ang_q), np.sin(ang_q)
ax.add_patch(FancyArrowPatch((0, 0), (qx, qy), arrowstyle="-|>", mutation_scale=18,
                             color=BLUE, lw=2.4))
ax.text(qx + 0.10, qy + 0.09, "q（位置 m = 3，转了 90°）", fontsize=10.3, color=BLUE, ha="left")

# k 在 30°
kx, ky = np.cos(ang_k), np.sin(ang_k)
ax.add_patch(FancyArrowPatch((0, 0), (kx, ky), arrowstyle="-|>", mutation_scale=18,
                             color=ORANGE, lw=2.4))
ax.text(kx + 0.06, ky - 0.06, "k（位置 n = 1）", fontsize=10.5, color=ORANGE)

# 夹角弧
ax.add_patch(Arc((0, 0), 1.2, 1.2, theta1=n * theta_deg, theta2=m * theta_deg,
                 color=GREEN, lw=2.2))
ax.text(0.44, 0.70, "60° = (n − m)·θ", fontsize=10.5, color=GREEN, ha="left",
        linespacing=1.5)

ax.text(0.52, 0.14, "k 转了 30°", fontsize=9.6, color=ORANGE)


ax.text(-1.26, -1.20, "把 q、k 各自按“我是第几个”旋转：\n"
                      "内积 = cos((n − m)θ) = cos 60° = 0.5\n"
                      "绝对位置 m、n 消失了，只剩距离。",
        fontsize=10.3, color=INK, linespacing=1.7)
ax.set_title("RoPE：按位置把向量转个角度，内积就只剩“隔多远”", fontsize=14,
             color=INK, weight="bold", pad=10)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\position-rope." + ext
    figB.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)
