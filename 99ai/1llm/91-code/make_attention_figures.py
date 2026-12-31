# -*- coding: utf-8 -*-
r"""20-transformer/01、02 四张配图

A. attn-flow   ：一次注意力的两段流程（三份副本 → 分配表 → 加权求和）
B. attn-weights：算出来的 4×4 权重热图，每行和 = 1
C. attn-sqrtd  ：为什么除以 √d（分数标准差随 d 长，softmax 跟着饱和）
D. attn-multihead：多头 = 把 768 维切成 12 份，各算一张表，再拼回

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" make_attention_figures.py
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyArrowPatch, Rectangle

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, GREEN, RED = "#2b6cb0", "#c05621", "#2f855a", "#c53030"
PURPLE = "#6b46c1"
DPI = 160
OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"


def softmax(z, axis=-1):
    z = z - z.max(axis=axis, keepdims=True)
    e = np.exp(z)
    return e / e.sum(axis=axis, keepdims=True)


# -------- 全篇共用的小例子（和 attention_demo.py 第 1 节同一份） --------
tokens = ["猫", "追", "狗", "。"]
d, n = 8, 4
rng = np.random.default_rng(7)
X = rng.normal(size=(n, d)) / np.sqrt(d)
Wq, Wk, Wv = (rng.normal(size=(d, d)) for _ in range(3))
Q, K, V = X @ Wq, X @ Wk, X @ Wv
S = Q @ K.T
A = softmax(S / np.sqrt(d))


def grid(ax, x0, y0, w, h, rows, cols, face, edge, alpha=0.9, lw=0.7):
    for r in range(rows):
        for c in range(cols):
            ax.add_patch(Rectangle((x0 + c * w, y0 + (rows - 1 - r) * h), w, h,
                                    fc=face, ec=edge, lw=lw, alpha=alpha))


def arrow(ax, p, q, color=GREY, lw=1.5, ms=11, style="-|>"):
    ax.add_patch(FancyArrowPatch(p, q, arrowstyle=style, mutation_scale=ms,
                                 color=color, lw=lw, shrinkA=1, shrinkB=1))


# ==================== A. 数据流 ====================
figA, ax = plt.subplots(figsize=(10.4, 9.2))
ax.set_xlim(0, 10.4)
ax.set_ylim(0, 9.2)
ax.axis("off")

ax.text(0.30, 8.50, "① 一个 8 维向量，乘三个矩阵，得到三份 8 维副本",
        fontsize=12.2, color=INK, weight="bold")

# --- 输入 X ---
gx, gy, cw, ch = 0.78, 5.50, 0.20, 0.20
grid(ax, gx, gy, cw, ch, n, d, "#bee3f8", "#4299e1")
for i, t in enumerate(tokens):
    ax.text(gx - 0.08, gy + (n - 1 - i) * ch + ch / 2, t, ha="right", va="center",
            fontsize=9.2, color=INK)
ax.text(gx + cw * d / 2, gy - 0.28, "X  4 × 8", ha="center", fontsize=9.6, color=GREY)

# --- 三个 W（8×8）---
WC = 0.115
wxs = [2.95, 4.15, 5.35]
wcy = [7.30, 5.90, 4.50]
for j, (nm, col) in enumerate([("Wq", ORANGE), ("Wk", GREEN), ("Wv", RED)]):
    bx, by = wxs[j], wcy[j] - (WC * d) / 2
    grid(ax, bx, by, WC, WC, d, d, "#fefcbf", col, alpha=0.9, lw=0.55)
    ax.text(bx + WC * d / 2, by - 0.22, nm, ha="center", fontsize=10.2, color=col,
            weight="bold")
    arrow(ax, (gx + cw * d + 0.05, gy + ch * n / 2), (bx - 0.06, wcy[j]), color=col,
          lw=1.1, ms=9)

# --- Q K V ---
QC = 0.18
qxs = 6.95
for j, (nm, col) in enumerate([("Q", ORANGE), ("K", GREEN), ("V", RED)]):
    by = wcy[j] - (QC * n) / 2
    grid(ax, qxs, by, QC, QC, n, d, "#fffaf0", col, alpha=0.95, lw=0.55)
    ax.text(qxs - 0.10, wcy[j], nm, ha="right", va="center", fontsize=11.5,
            color=col, weight="bold")
    arrow(ax, (wxs[j] + WC * d + 0.05, wcy[j]), (qxs - 0.10, wcy[j]), color=col,
          lw=1.2, ms=9)

ax.text(qxs + QC * d / 2, 8.15, "Q = X·Wq　K = X·Wk　V = X·Wv", ha="center",
        fontsize=10.6, color=INK)

# --- 第二段 ---
ax.text(0.30, 3.42, "② 用这张分配表，把 V 的内容加权平均回来",
        fontsize=12.2, color=INK, weight="bold")

# 分数矩阵
SC, sx, sy = 0.42, 1.45, 0.95
grid(ax, sx, sy, SC, SC, n, n, "#faf5ff", PURPLE, lw=0.8)
for r in range(n):
    for c in range(n):
        v = (S / np.sqrt(d))[r, c]
        ax.text(sx + c * SC + SC / 2, sy + (n - 1 - r) * SC + SC / 2, "%.2f" % v,
                ha="center", va="center", fontsize=7.2, color="#553c9a")
ax.text(sx + SC * n / 2, sy + SC * n + 0.20, "分数 S = Q·K^T", ha="center",
        fontsize=10.4, color=PURPLE, weight="bold")
ax.text(sx + SC * n / 2, sy - 0.30, "4 × 4，越大 = 越该看", ha="center",
        fontsize=8.8, color=GREY)

# 权重矩阵
ax0, ay, = 4.95, 0.95
grid(ax, ax0, ay, SC, SC, n, n, "#faf5ff", PURPLE, lw=0.8)
for r in range(n):
    for c in range(n):
        v = A[r, c]
        ax.text(ax0 + c * SC + SC / 2, ay + (n - 1 - r) * SC + SC / 2, "%.2f" % v,
                ha="center", va="center", fontsize=7.2, color="#553c9a")
ax.text(ax0 + SC * n / 2, ay + SC * n + 0.20, "权重 A = softmax(S/√d)", ha="center",
        fontsize=10.4, color=PURPLE, weight="bold")
ax.text(ax0 + SC * n / 2, ay - 0.30, "每行加起来 = 1", ha="center",
        fontsize=8.8, color=GREY)

arrow(ax, (sx + SC * n + 0.10, sy + SC * n / 2), (ax0 - 0.08, ay + SC * n / 2),
      color=PURPLE, lw=1.6, ms=12)
ax.text((sx + SC * n + ax0) / 2, sy + SC * n / 2 + 0.22, "softmax\n÷ √d",
        ha="center", fontsize=9.0, color=PURPLE)

# 输出
ox, oy = 8.55, 1.25
grid(ax, ox, oy, QC, QC, n, d, "#c6f6d5", "#38a169")
ax.text(ox + QC * d / 2, oy + QC * n + 0.18, "输出  4 × 8", ha="center",
        fontsize=9.8, color=GREEN)
arrow(ax, (ax0 + SC * n + 0.10, ay + SC * n / 2), (ox - 0.08, oy + QC * n / 2),
      color=GREEN, lw=1.7, ms=13)
ax.text((ax0 + SC * n + ox) / 2, ay + SC * n / 2 + 0.34, "× V\n求和", ha="center",
        fontsize=9.0, color=GREEN)

ax.text(0.30, 0.26, "V 不参与打分，只提供被搬运的内容；形状进来是 4 × 8、出去还是 4 × 8，换掉的只是每行的含义。",
        fontsize=9.8, color=INK)

ax.set_title("一次注意力：三份副本 → 一张分配表 → 加权求和，形状不变",
             fontsize=14.5, color=INK, weight="bold", pad=10)

for ext in ("png", "svg"):
    p = OUT + r"\attn-flow." + ext
    figA.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
    print("saved:", p)
plt.close(figA)


# ==================== B. 权重热图 ====================
figB, ax = plt.subplots(figsize=(7.6, 6.4))
im = ax.imshow(A, cmap="YlGnBu", vmin=0, vmax=A.max())
ax.set_xticks(range(n))
ax.set_xticklabels(tokens, fontsize=12)
ax.set_yticks(range(n))
ax.set_yticklabels(tokens, fontsize=12)
ax.set_xlabel("被看的 token（K 的主人）", fontsize=11, color=INK)
ax.set_ylabel("正在看的 token（Q 的主人）", fontsize=11, color=INK)
for r in range(n):
    for c in range(n):
        v = A[r, c]
        ax.text(c, r, "%.2f" % v, ha="center", va="center", fontsize=12.5,
                color="white" if v > 0.45 else INK, weight="bold")
for r in range(n):
    ax.text(n - 0.42, r, "和 = 1", ha="left", va="center", fontsize=9.4, color=GREY)
ax.set_xlim(-0.5, n + 0.4)
figB.colorbar(im, ax=ax, shrink=0.72, label="权重")
ax.set_title("每一行都是一次分配：四个数加起来必须等于 1", fontsize=13.5,
             color=INK, weight="bold", pad=12)
figB.subplots_adjust(bottom=0.19)
figB.text(0.5, 0.045, "数字来自随机初始化的玩具模型，只用来核对形状与“行和 = 1”；\n"
                     "真实训练过的模型里，第 i 行才真的表示“第 i 个词在看谁”。",
          ha="center", fontsize=9.8, color=INK, linespacing=1.7)

for ext in ("png", "svg"):
    p = OUT + r"\attn-weights." + ext
    figB.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
    print("saved:", p)
plt.close(figB)


# ==================== C. 为什么除以 √d ====================
def probe(dim, scale, n_cand=5, trials=4000):
    r = np.random.default_rng(0)
    q = r.normal(size=(trials, dim))
    k = r.normal(size=(trials, n_cand, dim))
    s = np.einsum("td,tcd->tc", q, k)
    if scale:
        s = s / np.sqrt(dim)
    a = softmax(s)
    ent = -(a * np.log(a)).sum(axis=1)
    return s.std(), a.max(axis=1).mean(), ent.mean()


dims = np.array([4, 8, 16, 32, 64, 128, 256, 512, 768, 1024, 2048, 4096])
raw = np.array([probe(int(x), False) for x in dims])
sca = np.array([probe(int(x), True) for x in dims])

figC, (ax1, ax2) = plt.subplots(1, 2, figsize=(13.8, 6.0))
figC.subplots_adjust(top=0.80, bottom=0.19, wspace=0.28)

ax1.set_xscale("log", base=2)
ax1.plot(dims, raw[:, 0], "o-", color=RED, lw=2, ms=5, label="不除 √d：标准差 ≈ √d")
ax1.plot(dims, sca[:, 0], "s-", color=BLUE, lw=2, ms=5, label="除以 √d：标准差 ≈ 1")
ax1.set_xlabel("向量维度 d（对数轴）", fontsize=11)
ax1.set_ylabel("Q·K^T 这批分数的标准差", fontsize=11)
ax1.set_title("维度越高，原始分数越“炸开”", fontsize=12.5, color=INK, weight="bold")
ax1.legend(fontsize=9.6, loc="upper left")
ax1.grid(alpha=0.25)
ax1.annotate("d = 768：标准差 27.6\n= √768，方差就等于 d", xy=(768, raw[8, 0]),
             xytext=(30, 46), fontsize=9.4, color=RED,
             arrowprops=dict(arrowstyle="->", color=RED, lw=1.1))

ax2.set_xscale("log", base=2)
ax2.plot(dims, raw[:, 1], "o-", color=RED, lw=2, ms=5, label="不除 √d：最大权重")
ax2.plot(dims, sca[:, 1], "s-", color=BLUE, lw=2, ms=5, label="除以 √d：最大权重")
ax2.axhline(0.2, color=GREY, ls="--", lw=1.2)
ax2.text(4.4, 0.225, "完全平摊时 1/5 = 0.2", fontsize=9.2, color=GREY)
ax2.set_ylim(0.1, 1.04)
ax2.set_xlabel("向量维度 d（对数轴）", fontsize=11)
ax2.set_ylabel("平均最大权重（5 个候选）", fontsize=11)
ax2.set_title("不缩放时，维度一高就退化成“只挑一个”", fontsize=12.5, color=INK,
              weight="bold")
ax2.legend(fontsize=9.6, loc="lower right")
ax2.grid(alpha=0.25)

figC.suptitle("除以 √d：让分数的“脾气”不随维度变", fontsize=15, color=INK,
              weight="bold", y=0.95)
figC.text(0.5, 0.045, "d = 4096 不缩放：最大权重 0.988、熵 0.03——除了最高分那一格，"
                      "其余位置的权重和梯度都接近 0。",
          ha="center", fontsize=10.4, color=INK)

for ext in ("png", "svg"):
    p = OUT + r"\attn-sqrtd." + ext
    figC.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
    print("saved:", p)
plt.close(figC)


# ==================== D. 多头 ====================
figD, ax = plt.subplots(figsize=(14.4, 5.9))
ax.set_xlim(0, 14.4)
ax.set_ylim(0.75, 5.85)
ax.axis("off")

H, seg_h = 12, 3.60 / 12
# --- 左：切成 12 份 ---
ax.add_patch(Rectangle((0.75, 1.55), 0.90, 3.60, fc="#e2e8f0", ec=GREY, lw=1.2))
for i in range(H):
    y = 1.55 + i * seg_h
    ax.add_patch(Rectangle((0.75, y), 0.90, seg_h,
                           fc="#bee3f8" if i % 2 == 0 else "#c6f6d5", ec="white", lw=1.0))
ax.text(1.20, 5.35, "输入 768 维", ha="center", fontsize=11, color=INK, weight="bold")
ax.text(1.20, 1.10, "切成 12 份\n每份 64 维\n分别送进 12 个头", ha="center", fontsize=10.2,
        color=BLUE, linespacing=1.6)

# --- 中：三个代表头各算一张表 ---
HEAD_C = 0.30
heads = [(0, "头 1", "第 1–64 维"), (4, "头 5", "第 257–320 维"), (8, "头 9", "第 513–576 维")]
hx = [2.85, 5.05, 7.25]
rng2 = np.random.default_rng(3)
for i, (idx, nm, rng_txt) in enumerate(heads):
    y = 2.35
    w = softmax(rng2.normal(size=(4, 4)))
    grid(ax, hx[i], y, HEAD_C, HEAD_C, 4, 4, "white", GREY, lw=0.5)
    for r in range(4):
        for c in range(4):
            ax.add_patch(Rectangle((hx[i] + c * HEAD_C, y + (3 - r) * HEAD_C),
                                   HEAD_C, HEAD_C, fc=plt.cm.YlGnBu(w[r, c] * 2.6),
                                   ec="white", lw=0.5))
    ax.text(hx[i] + 2 * HEAD_C, y + 4 * HEAD_C + 0.22, nm, ha="center", fontsize=11,
            color=INK, weight="bold")
    ax.text(hx[i] + 2 * HEAD_C, y - 0.26, rng_txt, ha="center", fontsize=8.8, color=GREY)
    if i == 0:
        arrow(ax, (hx[i] - 0.55, y + 2 * HEAD_C), (hx[i] - 0.06, y + 2 * HEAD_C),
              color=GREY, lw=0.9, ms=8)

ax.text(hx[1] + 2 * HEAD_C, 4.62, "12 个头的权重表互相独立，每个只管 64 维里的“像不像”",
        ha="center", fontsize=10.6, color=INK)

# --- 右：拼回 ---
ax.add_patch(Rectangle((9.65, 1.55), 0.90, 3.60, fc="#e2e8f0", ec=GREY, lw=1.2))
for i in range(H):
    y = 1.55 + i * seg_h
    ax.add_patch(Rectangle((9.65, y), 0.90, seg_h,
                           fc="#fed7d7" if i % 2 == 0 else "#feebc8", ec="white", lw=1.0))
ax.text(10.10, 5.35, "输出 768 维", ha="center", fontsize=11, color=INK, weight="bold")
ax.text(10.10, 1.10, "12 份 64 维\n拼回 768 维", ha="center", fontsize=10.2,
        color=RED, linespacing=1.6)
arrow(ax, (hx[2] + 4 * HEAD_C + 0.06, 2.95), (9.58, 2.95), color=GREEN, lw=1.1, ms=9)
ax.text((hx[2] + 4 * HEAD_C + 9.58) / 2, 3.06, "拼接", ha="center", fontsize=9.0,
        color=GREEN)

# --- 参数账 ---
ax.text(11.35, 4.25, "多头不增加参数：", fontsize=11.2, color=INK, weight="bold")
ax.text(11.35, 3.50, "单头　3 × 768 × 768\n　　　= 1,769,472", fontsize=9.8, color=INK,
        linespacing=1.7, va="top")
ax.text(11.35, 2.55, "12 头　12 × 3 × 768 × 64\n　　　= 1,769,472", fontsize=9.8,
        color=INK, linespacing=1.7, va="top")
ax.text(11.35, 1.62, "只是把同一笔预算切成 12 份花，\n换来 12 种不同视角。", fontsize=9.8,
        color=GREY, linespacing=1.7, va="top")

ax.set_title("多头注意力：同一个向量，切成 12 个窄视角各看一遍", fontsize=14.5,
             color=INK, weight="bold", pad=10)

for ext in ("png", "svg"):
    p = OUT + r"\attn-multihead." + ext
    figD.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
    print("saved:", p)
plt.close(figD)
