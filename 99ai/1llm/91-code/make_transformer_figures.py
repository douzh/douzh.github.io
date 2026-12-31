# -*- coding: utf-8 -*-
r"""20-transformer 04–08 五张配图

A. mask-matrix    ：4×4 分数表 → 盖上因果掩码 → softmax 后上三角是 0
B. residual-ln    ：Pre-LN 与 Post-LN 两种排布（残差支路挂在哪儿）
C. ffn-block      ：三个 token 各走一遍同一个 FFN，位置之间不交流
D. forward-pipeline：token → 12 层 → logits 的完整形状账与参数账
E. context-cost   ：n² 的算力账单、n 的 KV cache 账单

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" make_transformer_figures.py
"""
import os

import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyArrowPatch, Rectangle, FancyBboxPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, GREEN, RED = "#2b6cb0", "#c05621", "#2f855a", "#c53030"
PURPLE = "#6b46c1"
DPI = 160
OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"


def save(fig, name):
    for ext in ("png", "svg"):
        p = os.path.join(OUT, f"{name}.{ext}")
        fig.savefig(p, dpi=DPI, bbox_inches="tight", facecolor="white")
        print("saved:", p)
    plt.close(fig)


def arrow(ax, p, q, color=GREY, lw=1.6, ms=12, style="-|>"):
    ax.add_patch(FancyArrowPatch(p, q, arrowstyle=style, mutation_scale=ms,
                                 color=color, lw=lw, shrinkA=1, shrinkB=1))


def box(ax, x, y, w, h, text, fc="white", ec=GREY, lw=1.2, fs=11, color=INK, rad=0.02):
    ax.add_patch(FancyBboxPatch((x, y), w, h, boxstyle=f"round,pad=0,rounding_size={rad}",
                                fc=fc, ec=ec, lw=lw))
    ax.text(x + w / 2, y + h / 2, text, ha="center", va="center", fontsize=fs, color=color)


# ==================== A. 因果掩码 ====================
tokens = ["猫", "追", "狗", "。"]
S = np.array([[-0.077, -0.121, 0.785, 0.988],
              [0.122, 0.146, 1.205, 0.560],
              [-0.371, -0.378, 0.595, 1.615],
              [0.302, -0.066, 1.097, 0.426]])
A = np.array([[1.000, 0.000, 0.000, 0.000],
              [0.494, 0.506, 0.000, 0.000],
              [0.217, 0.215, 0.569, 0.000],
              [0.199, 0.137, 0.439, 0.225]])

figA, axes = plt.subplots(1, 2, figsize=(13.0, 5.9))
for ax, gridv, title, sub, do_mask in [
    (axes[0], S, "① 分数表：$q_i \\cdot k_j / \\sqrt{d}$",
     "灰色那 6 格就是待会儿要填成极小值的上三角", False),
    (axes[1], A, "② 遮掉上三角，再 softmax",
     "被遮的格子直接是 0.000，行和仍然 = 1", True),
]:
    ax.set_xlim(-0.85, 4.15)
    ax.set_ylim(-1.35, 4.25)
    ax.axis("off")
    for i in range(4):
        for j in range(4):
            masked = do_mask and j > i
            upcoming = (not do_mask) and j > i
            fc = "#edf2f7" if (masked or upcoming) else ("#bee3f8" if i == j else "white")
            ec = "#cbd5e0" if (masked or upcoming) else GREY
            ax.add_patch(Rectangle((j, 3 - i), 1, 1, fc=fc, ec=ec, lw=1.0))
            if masked:
                ax.text(j + 0.5, 3 - i + 0.5, "×", ha="center", va="center",
                        fontsize=17, color="#a0aec0")
            else:
                v = gridv[i, j]
                txt = f"{v:.3f}" if do_mask else f"{v:.2f}"
                ax.text(j + 0.5, 3 - i + 0.5, txt, ha="center", va="center",
                        fontsize=12, color=INK)
        ax.text(-0.12, 3 - i + 0.5, f"位置 {i}「{tokens[i]}」", ha="right", va="center",
                fontsize=10.5, color=GREY)
    for j in range(4):
        ax.text(j + 0.5, 4.08, f"看「{tokens[j]}」", ha="center", va="bottom",
                fontsize=10.5, color=GREY)
    ax.text(2.0, 4.62, title, ha="center", va="bottom", fontsize=13.5, color=INK)
    ax.text(2.0, -0.95, sub, ha="center", va="center", fontsize=10.5, color=GREY)
figA.text(0.5, 0.015,
          "训练时 n 行同时算：第 i 行只能看前 i+1 个位置。上三角不是“算完再删”，"
          "而是 softmax 之前就填成一个极大的负数。",
          ha="center", fontsize=10.8, color=INK)
save(figA, "mask-matrix")

# ==================== B. Pre-LN 与 Post-LN ====================
figB, ax = plt.subplots(figsize=(12.4, 7.6))
ax.set_xlim(0, 12.4)
ax.set_ylim(0, 7.6)
ax.axis("off")

for cx, mode, color in [(2.0, "Pre-LN", BLUE), (8.2, "Post-LN", ORANGE)]:
    ax.text(cx + 1.1, 7.05, mode, ha="center", va="center", fontsize=15, color=color)
    ys = [5.9, 4.75, 3.6, 2.45, 1.3]
    labels = ["$y_l$", "LN", "子层（注意力 / FFN）", "⊕", "$y_{l+1}$"]
    if mode == "Post-LN":
        labels = ["$y_l$", "子层（注意力 / FFN）", "⊕", "LN", "$y_{l+1}$"]
    for y, lab in zip(ys, labels):
        fc = "#f7fafc" if lab in ("$y_l$", "$y_{l+1}$") else "white"
        box(ax, cx, y - 0.38, 2.2, 0.76, lab, fc=fc, ec=color, fs=10.5,
            lw=1.5 if lab in ("LN", "⊕") else 1.1)
        ax.text(cx - 0.12, y, "", ha="center", va="center")
    for k in range(4):
        arrow(ax, (cx + 1.1, ys[k] - 0.38), (cx + 1.1, ys[k + 1] + 0.38), color=color)
    # 残差支路：从 y_l 跳到 ⊕
    idx_dot = 3 if mode == "Post-LN" else 3
    y_dot = ys[3] if mode == "Post-LN" else ys[3]
    xa = cx + 2.2
    ax.add_patch(FancyArrowPatch((xa, ys[0]), (xa + 0.9, ys[0]), arrowstyle="-",
                                 color=color, lw=1.4, shrinkA=0, shrinkB=0))
    ax.add_patch(FancyArrowPatch((xa + 0.9, ys[0]), (xa + 0.9, y_dot + 0.5), arrowstyle="-",
                                 color=color, lw=1.4, shrinkA=0, shrinkB=0))
    ax.add_patch(FancyArrowPatch((xa + 0.9, y_dot + 0.5), (cx + 2.2, y_dot + 0.5),
                                 arrowstyle="-|>", mutation_scale=12, color=color, lw=1.4,
                                 shrinkA=0, shrinkB=0))
    ax.text(xa + 1.02, (ys[0] + y_dot) / 2, "残差\n支路", ha="left", va="center",
            fontsize=9.5, color=color)

ax.text(1.1, 0.35, "归一在支路里：主干是一条不动的加法高速路，\n每层只往上加一点修正。",
        ha="left", va="center", fontsize=10.8, color=BLUE)
ax.text(7.3, 0.35, "归一压在主干上：每层都把整条路\n重新写一遍，尺度永远钉在 1。",
        ha="left", va="center", fontsize=10.8, color=ORANGE)
ax.text(6.2, 6.55, "同一个 block 的两种排布：区别只在 LayerNorm 站在残差加号之前还是之后",
        ha="center", va="center", fontsize=11.5, color=INK)
save(figB, "residual-ln")

# ==================== C. FFN ====================
figC, ax = plt.subplots(figsize=(12.6, 6.4))
ax.set_xlim(0, 12.6)
ax.set_ylim(0, 6.4)
ax.axis("off")

ax.text(6.3, 6.05, "三个 token 各走一遍同一条 FFN：768 → 3072 → 768", ha="center",
        fontsize=13.5, color=INK)
ax.add_patch(FancyBboxPatch((4.55, 1.55), 3.4, 3.75, boxstyle="round,pad=0,rounding_size=0.12",
                            fc="#f7fafc", ec=GREY, lw=1.3, ls="--"))
ax.text(6.25, 5.5, "FFN（每个位置都算一遍）", ha="center", fontsize=11, color=GREY)
box(ax, 5.0, 3.75, 2.5, 0.62, "768 × 3072\n放大到 3072", ec=ORANGE, fs=9.8)
ax.text(6.25, 3.3, "GeLU", ha="center", va="center", fontsize=10, color=RED)
box(ax, 5.0, 2.35, 2.5, 0.62, "3072 × 768\n压回 768", ec=ORANGE, fs=9.8)

for i, (y, col) in enumerate([(4.35, BLUE), (3.2, GREEN), (2.05, PURPLE)]):
    box(ax, 0.55, y - 0.34, 1.55, 0.68, f"token {i+1}\n768 个数", ec=col, fs=9.6)
    box(ax, 10.45, y - 0.34, 1.55, 0.68, f"token {i+1}\n768 个数", ec=col, fs=9.6)
    arrow(ax, (2.1, y), (4.5, y), color=col, lw=1.5)
    arrow(ax, (8.0, y), (10.45, y), color=col, lw=1.5)

ax.text(6.3, 1.05, "三行共用同一个 $W_1$、$W_2$，但第 1 行算出来的数完全用不到第 2 行的任何数字——",
        ha="center", fontsize=10.8, color=INK)
ax.text(6.3, 0.62, "“按位置独立”就是这个意思：它把每个位置的内容各自加工一遍，不做任何跨位置交流。",
        ha="center", fontsize=10.8, color=INK)
save(figC, "ffn-block")

# ==================== D. 完整前向 ====================
figD, ax = plt.subplots(figsize=(13.4, 9.0))
ax.set_xlim(0, 13.4)
ax.set_ylim(0, 9.0)
ax.axis("off")

stages = [
    ("token ID：n 个整数", "词表里查编号", "#edf2f7", "—"),
    ("查表：n × 768", "embedding 矩阵取行", "#f7fafc", "38,597,376"),
    ("加位置：n × 768", "位置编码逐位相加", "#f7fafc", "786,432"),
    ("12 × 一个 block：LN → 注意力 → ⊕ → LN → FFN → ⊕", "每层 7,087,872", "#ebf8ff", "85,054,464"),
    ("最终 LayerNorm", "把最后一层压回标准尺度", "#f7fafc", "1,536"),
    ("输出层：768 → 50257", "和词表 embedding 共用", "#fffaf0", "0"),
    ("50257 个 logits → 概率", "取最后一个位置，softmax", "#edf2f7", "—"),
]
y = 8.5
for i, (title, note, fc, param) in enumerate(stages):
    h = 0.85 if i == 3 else 0.68
    box(ax, 1.5, y - h, 6.6, h, title, fc=fc, ec=BLUE if i == 3 else GREY,
        fs=11 if i != 3 else 10.6)
    ax.text(8.35, y - h / 2 + 0.04, note, ha="left", va="center", fontsize=9.6, color=GREY)
    ax.text(11.45, y - h / 2 + 0.04, param, ha="right", va="center", fontsize=10.2, color=ORANGE)
    if i < len(stages) - 1:
        arrow(ax, (4.8, y - h), (4.8, y - h - 0.40), color=GREY)
    y -= h + 0.40

ax.text(11.45, 8.78, "参数个数", ha="right", fontsize=10, color=ORANGE)
ax.text(1.5, 0.45, "合计 = 38,597,376 + 786,432 + 85,054,464 + 1,536 = 124,439,808（GPT-2 small 的 1.24 亿）",
        ha="left", fontsize=11.2, color=INK)
save(figD, "forward-pipeline")

# ==================== E. 长上下文的账单 ====================
D, N_LAYER = 768, 12
ns = np.logspace(np.log10(256), np.log10(131072), 200)
attn = 4 * ns ** 2 * D
ffn = 16 * ns * D * D
kv = 2 * N_LAYER * ns * D * 2 / 1024 / 1024  # MiB, 单条请求 float16

figE, (ax1, ax2) = plt.subplots(1, 2, figsize=(13.6, 5.6))

ax1.plot(ns, attn / 1e9, color=RED, lw=2.4, label="注意力 表乘表 $4n^2d$")
ax1.plot(ns, ffn / 1e9, color=BLUE, lw=2.4, label="FFN $16nd^2$")
ax1.set_xscale("log")
ax1.set_yscale("log")
ax1.set_xlabel("上下文长度 n", fontsize=11)
ax1.set_ylabel("每层乘加量（GFLOP）", fontsize=11)
ax1.set_title("① 算力：一项随 $n^2$，一项随 $n$", fontsize=12.5)
ax1.legend(fontsize=10, frameon=False, loc="upper left")
ax1.grid(alpha=0.25, which="both")
ax1.axvline(4 * D, color=GREY, ls="--", lw=1.2)
ax1.annotate(f"交叉点 n = 4d = {4*D}", xy=(4 * D, 4 * (4 * D) ** 2 * D / 1e9),
             xytext=(600, 3000), fontsize=10, color=GREY,
             arrowprops=dict(arrowstyle="-|>", color=GREY, lw=1.0))
for n0 in (2048, 8192):
    ax1.plot([n0], [4 * n0 ** 2 * D / 1e9], "o", color=RED, ms=5)
    ax1.text(n0, 4 * n0 ** 2 * D / 1e9 * 1.6, f"{n0}\n{4*n0**2*D/1e9:.0f} GF",
             fontsize=9, color=RED, ha="center")

ax2.plot(ns, kv, color=GREEN, lw=2.4, label="单条请求")
ax2.plot(ns, kv * 32, color=PURPLE, lw=2.4, label="batch 32")
ax2.set_xscale("log")
ax2.set_yscale("log")
ax2.set_xlabel("上下文长度 n", fontsize=11)
ax2.set_ylabel("KV cache（MiB，float16）", fontsize=11)
ax2.set_title("② 显存：KV cache 随 $n$ 线性涨", fontsize=12.5)
ax2.legend(fontsize=10, frameon=False, loc="upper left")
ax2.grid(alpha=0.25, which="both")
for n0 in (2048, 8192, 32768):
    v = 2 * N_LAYER * n0 * D * 2 / 1024 / 1024
    ax2.plot([n0], [v], "o", color=GREEN, ms=5)
    ax2.text(n0, v * 0.45, f"{n0}：{v:.0f} MiB", fontsize=9, color=GREEN, ha="center")

figE.text(0.5, -0.02,
          "n 从 2048 到 8192：长度 ×4，注意力算力 ×16，KV cache ×4 ——"
          "而“真正用上”的那部分通常涨得比 4 倍少。",
          ha="center", fontsize=10.8, color=INK)
save(figE, "context-cost")
print("done")
