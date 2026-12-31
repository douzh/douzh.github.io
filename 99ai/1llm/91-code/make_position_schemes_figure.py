# -*- coding: utf-8 -*-
r"""10-llm-basics/03 位置编码：四种方案各自长什么样

A. 左上：正弦编码的四对维度（波长 6.3 / 62.8 / 628 / 6283）
B. 右上：正弦编码的位置间余弦 —— 只在短距离单调，之后绕回来
C. 左下：ALiBi 的惩罚矩阵（头 1，m = 0.5）
D. 右下：RoPE 的 cos(距离 × θ)：单频率会振荡，多频率平均才平滑衰减

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" make_position_schemes_figure.py
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, GREEN, RED = "#2b6cb0", "#c05621", "#2f855a", "#c53030"
PURPLE = "#6b46c1"
DPI = 160
OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"

d = 8
def sinusoid(pos, dim=8, base=10000.0):
    v = np.zeros(dim)
    for i in range(dim // 2):
        denom = base ** (2 * i / dim)
        v[2 * i] = np.sin(pos / denom)
        v[2 * i + 1] = np.cos(pos / denom)
    return v


fig, axes = plt.subplots(2, 2, figsize=(13.8, 10.6))
fig.subplots_adjust(hspace=0.40, wspace=0.26, top=0.885, bottom=0.10)

# ---------- A. 正弦编码的四对维度 ----------
axA = axes[0][0]
pos = np.arange(0, 61)
for i, (col, lab) in enumerate([(RED, "第 0 对（波长 6.3）"), (ORANGE, "第 1 对（62.8）"),
                                (GREEN, "第 2 对（628）"), (BLUE, "第 3 对（6283）")]):
    denom = 10000 ** (2 * i / d)
    axA.plot(pos, np.sin(pos / denom), color=col, lw=1.9, label=lab)
axA.axhline(0, color=GREY, lw=0.8, ls=":")
axA.set_xlabel("位置 pos", fontsize=10.5)
axA.set_ylabel("sin(pos / 分母)", fontsize=10.5)
axA.set_ylim(-1.25, 1.95)
axA.legend(fontsize=9.2, loc="upper center", ncol=2, framealpha=0.95)
axA.grid(alpha=0.22)
axA.set_title("正弦编码：低位转得快，高位几乎是直线", fontsize=12.2, color=INK,
              weight="bold")

# ---------- B. 位置间余弦 ----------
axB = axes[0][1]
P = np.array([sinusoid(p) for p in range(0, 41)])
Pn = P / np.linalg.norm(P, axis=1, keepdims=True)
cosv = Pn[0] @ Pn.T
ks = np.arange(0, 21)
axB.plot(ks, cosv[:21], "o-", color=PURPLE, lw=2, ms=4.5)
axB.axhline(0, color=GREY, lw=0.8, ls=":")
axB.set_xlabel("与 pos = 0 的距离（个位置）", fontsize=10.5)
axB.set_ylabel("两个位置向量的余弦", fontsize=10.5)
axB.set_ylim(-0.05, 1.16)
axB.grid(alpha=0.22)
axB.set_title("正弦编码只在短距离内“越远越不像”", fontsize=12.2, color=INK,
              weight="bold")
for k, txt, dx, dy in [(1, "距离 1：0.884", 2.0, 0.10), (3, "距离 3：0.491（这一段最低）", 3.4, -0.30),
                       (5, "距离 5：0.790（又绕回来了）", 7.4, 0.10)]:
    axB.annotate(txt, xy=(k, cosv[k]), xytext=(k + dx - 1.2, cosv[k] + dy), fontsize=9.2,
                 color=INK, arrowprops=dict(arrowstyle="->", color=GREY, lw=0.9))

# ---------- C. ALiBi 惩罚矩阵 ----------
axC = axes[1][0]
n, m = 8, 0.5
bias = -m * np.abs(np.subtract.outer(np.arange(n), np.arange(n)))
im = axC.imshow(bias, cmap="YlOrRd_r", vmin=bias.min(), vmax=0)
axC.set_xticks(range(n))
axC.set_yticks(range(n))
axC.set_xlabel("被看的 token j", fontsize=10.5)
axC.set_ylabel("正在看的 token i", fontsize=10.5)
for i in range(n):
    for j in range(n):
        v = bias[i, j]
        if abs(i - j) <= 2:
            axC.text(j, i, "−%.1f" % abs(v) if v else "0", ha="center", va="center",
                     fontsize=9.0, color=INK if v > -1.6 else "white")
axC.set_title("ALiBi：离得越远，扣得越多（头 1，m = 0.5）", fontsize=12.2, color=INK,
              weight="bold")

fig.colorbar(im, ax=axC, fraction=0.046, pad=0.03, label="加到分数上的偏置")

# ---------- D. RoPE 的 cos(距离 × θ) ----------
axD = axes[1][1]
thetas8 = [10000 ** (-2 * i / d) for i in range(1, d // 2 + 1)]
dist = np.arange(1, 121)
for th, col, lab in zip(thetas8, [RED, ORANGE, GREEN, BLUE],
                        ["平面 1（θ=0.1）", "平面 2（0.01）", "平面 3（0.001）",
                         "平面 4（0.0001）"]):
    axD.plot(dist, np.cos(dist * th), color=col, lw=1.0, alpha=0.7, label=lab)
th128 = np.array([10000 ** (-2 * i / 128) for i in range(1, 65)])
avg128 = np.array([np.mean(np.cos(x * th128)) for x in dist])
axD.plot(dist, avg128, color=INK, lw=2.6, label="64 个平面的平均（d=128）")
axD.axhline(0, color=GREY, lw=0.8, ls=":")
axD.set_xlabel("距离 |m − n|", fontsize=10.5)
axD.set_ylabel("cos(距离 × θ)", fontsize=10.5)
axD.set_ylim(-1.25, 1.45)
axD.legend(fontsize=8.8, loc="lower left", ncol=2, framealpha=0.95)
axD.grid(alpha=0.22)
axD.set_title("RoPE：单个频率会绕回来，频率一多才平滑衰减", fontsize=12.2, color=INK,
              weight="bold")
axD.annotate("距离 120：平均 %.2f" % avg128[-1], xy=(120, avg128[-1]),
             xytext=(62, 0.78), fontsize=9.2, color=INK,
             arrowprops=dict(arrowstyle="->", color=GREY, lw=0.9))

fig.suptitle("四种位置编码，各自长什么样", fontsize=15.5, color=INK, weight="bold",
             y=0.955)
fig.text(0.5, 0.028, "左上与右上＝正弦（加在入口）　　左下＝ALiBi（加在每层分数上）　　"
                     "右下＝RoPE（每层旋转 Q、K）",
         ha="center", fontsize=10.2, color=INK)

for ext in ("png", "svg"):
    p = OUT + r"\position-schemes." + ext
    fig.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
    print("saved:", p)
