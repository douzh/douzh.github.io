# -*- coding: utf-8 -*-
"""10-llm-basics/03 三张配图：
A. lm-shift：输入与标签是同一段文本错开一位，一个窗口自动造出 n−1 个样本
B. lm-sampling：同一批 logits，四种抽法的分布对比（数字与笔记手算一致）
C. lm-machine：语言模型是一台 token 概率机——n 个位置各吐一排，最后一排展开成 50257 维分布
"""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

matplotlib.rcParams["font.family"] = "Microsoft YaHei"
matplotlib.rcParams["axes.unicode_minus"] = False
matplotlib.rcParams["svg.fonttype"] = "path"

INK, GREY = "#2d3748", "#718096"
BLUE, ORANGE, RED, GREEN = "#2b6cb0", "#c05621", "#c53030", "#2f855a"

# ================= A. 错开一位 =================
figA, ax = plt.subplots(figsize=(13.0, 4.6))
ax.set_xlim(0, 13.0)
ax.set_ylim(0, 4.72)
ax.axis("off")

chars = ["床", "前", "明", "月", "光", "，", "疑", "是"]
labels = ["前", "明", "月", "光", "，", "疑", "是"]
bw, gap, x0 = 1.22, 0.10, 1.35
yt, yb = 2.95, 1.05

for i, c in enumerate(chars):
    x = x0 + i * (bw + gap)
    ax.add_patch(FancyBboxPatch((x, yt), bw, 0.86, boxstyle="round,pad=0.02,rounding_size=0.08",
                                fc="#ebf8ff", ec=BLUE, lw=1.4))
    ax.text(x + bw / 2, yt + 0.43, c, ha="center", va="center", fontsize=14, color=INK)

# 标签行整体右移一格：第 i 个标签画在第 i+1 格的位置上
for i, c in enumerate(labels):
    x = x0 + (i + 1) * (bw + gap)
    ax.add_patch(FancyBboxPatch((x, yb), bw, 0.86, boxstyle="round,pad=0.02,rounding_size=0.08",
                                fc="#fffaf0", ec=ORANGE, lw=1.4))
    ax.text(x + bw / 2, yb + 0.43, c, ha="center", va="center", fontsize=14, color=INK)

for i in range(7):
    x1 = x0 + i * (bw + gap) + bw / 2
    x2 = x0 + (i + 1) * (bw + gap) + bw / 2
    ax.add_patch(FancyArrowPatch((x1, yt - 0.04), (x2, yb + 0.90), arrowstyle="-|>",
                                 mutation_scale=13, color="#a0aec0", lw=1.3,
                                 connectionstyle="arc3,rad=-0.12"))

ax.text(0.15, 3.38, "输入 x", fontsize=10.5, color=BLUE, weight="bold")
ax.text(0.15, 1.48, "标签 y", fontsize=10.5, color=ORANGE, weight="bold")
ax.text(0.15, 0.68, "（整体右移一格）", fontsize=9.4, color=GREY)

ax.text(0.15, 4.36, "一个 8 字的窗口，自动造出 7 个训练样本；一个 2048 的窗口，就是 2047 个。", fontsize=10.5, color=INK)

ax.text(0.15, 0.22, "标签不是人标的：把同一段文本错开一位，答案就是它自己——这叫自监督。",
        fontsize=10.2, color=INK)

ax.set_title("训练数据长什么样：输入和标签是同一段话，只差一格",
             fontsize=14.5, color=INK, weight="bold", pad=12)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-shift." + ext
    figA.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= B. 采样策略 =================
probs = {
    "贪心 / T→0": [1.0, 0.0, 0.0],
    "T = 1（原样）": [0.665, 0.245, 0.090],
    "T = 2（抹平）": [0.506, 0.307, 0.186],
    "T = 0.5（更尖）": [0.867, 0.117, 0.016],
    "top-p = 0.8（砍尾）": [0.731, 0.269, 0.0],
}
order = ["T = 0.5（更尖）", "T = 1（原样）", "T = 2（抹平）", "top-p = 0.8（砍尾）"]

figB, axes = plt.subplots(1, 4, figsize=(13.4, 4.3), sharey=True)
for ax, key in zip(axes, order):
    vals = probs[key]
    cols = [GREEN, "#a0aec0", "#cbd5e0"]
    bars = ax.bar(["第1", "第2", "第3"], vals, color=cols, width=0.62, edgecolor="none")
    for b, v in zip(bars, vals):
        if key.startswith("top-p") and v == 0:
            b.set_color("white")
            b.set_edgecolor("#cbd5e0")
            b.set_linestyle("--")
            ax.text(b.get_x() + b.get_width() / 2, 0.045, "砍掉", ha="center",
                    fontsize=9.5, color=RED)
        else:
            ax.text(b.get_x() + b.get_width() / 2, v + 0.035, f"{v:.3f}",
                    ha="center", fontsize=10, color=INK)
    ax.set_ylim(0, 1.18)
    ax.set_title(key, fontsize=11.5, color=INK, pad=8)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    ax.tick_params(colors=GREY, labelsize=10)
    ax.grid(True, axis="y", color="#edf2f7", lw=1.0)
    ax.set_axisbelow(True)
    ax.set_ylabel("概率", fontsize=9.6, color=GREY) if ax is axes[0] else None

axes[3].text(1.0, 1.04, "只留前 2 个\n重归一化到 1", fontsize=9.2, color=RED, ha="center", linespacing=1.4)

figB.suptitle("同一批 logits [2, 1, 0]，换一种抽法就是另一种风格", fontsize=15,
              color=INK, weight="bold", y=0.99)
figB.subplots_adjust(top=0.80, bottom=0.13, left=0.055, right=0.985, wspace=0.22)
figB.text(0.5, 0.015, "温度改的是“抽之前的分布”，top-p 改的是“只在多小的候选集里抽”——都不改模型本身的知识。",
          ha="center", fontsize=10, color=GREY)

for ext in ("png", "svg"):
    p = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-sampling." + ext
    figB.savefig(p, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", p)

# ================= C. 概率机：上文进，整排概率出 =================
V = 50257                      # GPT-2 small 的词表大小
cand = ["疑", "，", "明", "霜", "光"]
hi = np.array([4.2, 3.0, 2.3, 1.9, 1.35])   # 这 5 个候选的 logits（玩具设定）
TARGET_REST = 0.20             # 让其余 50252 个 token 合计占 20%，好画


def dist(low):
    lg = np.concatenate([hi, np.full(V - len(hi), low, dtype=float)])
    e = np.exp(lg - lg.max())
    return e / e.sum()


a, b = -25.0, 12.0
for _ in range(200):
    mid = (a + b) / 2
    if dist(mid)[len(hi):].sum() < TARGET_REST:
        a = mid
    else:
        b = mid
low = (a + b) / 2
p = dist(low)
rest = p[len(hi):].sum()
print("\n=== C. 概率机 ===")
print(f"low logit = {low:.4f}")
for c, v in zip(cand, p[:len(hi)]):
    print(f"  {c}  {v:.4f}")
print(f"  其余 {V - len(hi)} 个合计 {rest:.4f}")
print(f"  全部候选求和 = {p.sum():.6f}")

figC = plt.figure(figsize=(13.6, 5.6))
axL = figC.add_axes([0.02, 0.06, 0.56, 0.80])
axR = figC.add_axes([0.655, 0.26, 0.305, 0.54])

# ---- 左：一次前向，每个位置各吐一排 ----
axL.set_xlim(0, 10)
axL.set_ylim(0, 10)
axL.axis("off")
tokens = ["床", "前", "明", "月", "光"]
ys = [7.35, 6.45, 5.55, 4.65, 3.75]
bw2, bh2 = 1.0, 0.62

for c, y in zip(tokens, ys):
    axL.add_patch(FancyBboxPatch((0.30, y - bh2 / 2), bw2, bh2,
                                 boxstyle="round,pad=0.02,rounding_size=0.07",
                                 fc="#ebf8ff", ec=BLUE, lw=1.3))
    axL.text(0.30 + bw2 / 2, y, c, ha="center", va="center", fontsize=13, color=INK)

axL.add_patch(FancyBboxPatch((1.95, 3.05), 2.9, 5.0,
                             boxstyle="round,pad=0.02,rounding_size=0.12",
                             fc="#f7fafc", ec="#4a5568", lw=1.5))
axL.text(3.40, 7.35, "语言模型", ha="center", va="center", fontsize=13.5,
         color=INK, weight="bold")
axL.text(3.40, 6.75, "（一个函数）", ha="center", va="center", fontsize=10, color=GREY)
axL.text(3.40, 6.15, "参数几亿个\n但输入输出固定", ha="center", va="center",
         fontsize=9.8, color=GREY, linespacing=1.5)

for y in ys:
    axL.add_patch(FancyArrowPatch((1.34, y), (1.92, y), arrowstyle="-|>",
                                  mutation_scale=11, color="#a0aec0", lw=1.2))

band_h = 0.42
for i, (y, t) in enumerate(zip(ys, tokens)):
    is_last = i == len(tokens) - 1
    axL.add_patch(FancyBboxPatch((5.20, y - band_h / 2), 3.05, band_h,
                                 boxstyle="round,pad=0.01,rounding_size=0.05",
                                 fc=("#bee3f8" if is_last else "#f7fafc"),
                                 ec=(BLUE if is_last else "#cbd5e0"),
                                 lw=(1.8 if is_last else 1.0)))
    axL.add_patch(FancyArrowPatch((4.88, y), (5.16, y), arrowstyle="-|>",
                                  mutation_scale=10, color="#a0aec0", lw=1.1))
    axL.text(6.72, y, "50257 个数", ha="center", va="center", fontsize=9.6,
             color=(BLUE if is_last else GREY))

axL.text(5.20, 8.60, "输出：每个位置各一排", fontsize=11, color=INK, weight="bold")
axL.text(5.20, 8.08, "n 排 × 50257（每个 token 各一个分数）", fontsize=9.8, color=GREY)
axL.add_patch(FancyArrowPatch((8.35, ys[-1]), (9.25, ys[-1]), arrowstyle="-|>",
                              mutation_scale=12, color=GREEN, lw=1.8))
axL.text(9.32, ys[-1], "生成只用\n这一排", fontsize=9.6, color=GREEN,
         va="center", linespacing=1.4)
axL.text(0.30, 9.55, "一次前向：5 个 token 进去，5 排分数出来",
         fontsize=13, color=INK, weight="bold")
axL.text(0.30, 2.55, "训练：5 排全拿去和正确答案比（错位一位就是答案）", fontsize=10.2, color=INK)
axL.text(0.30, 2.05, "生成：只读最后一排 → 抽一个 token → 接回末尾 → 再算一遍",
         fontsize=10.2, color=INK)
axL.text(0.30, 1.20, "同一次前向，两种用法。机器不变，只是取哪一排不同。",
         fontsize=10.2, color=GREY)

# ---- 右：最后一排展开 ----
names = cand + [f"其余 {V - len(cand)} 个"]
vals = list(p[:len(cand)]) + [rest]
colors = [BLUE, "#4299e1", "#63b3ed", "#90cdf4", "#bee3f8", "#cbd5e0"]
ypos = np.arange(len(names))[::-1]

axR.barh(ypos, vals, color=colors, height=0.62, edgecolor="none")
for y, v, nm in zip(ypos, vals, names):
    axR.text(v + 0.008, y, f"{v:.3f}", va="center", fontsize=10.2, color=INK)
axR.set_yticks(ypos)
axR.set_yticklabels(names, fontsize=11, color=INK)
axR.set_xlim(0, max(vals) * 1.42)
for s in ("top", "right"):
    axR.spines[s].set_visible(False)
axR.tick_params(colors=GREY, labelsize=9.5)
axR.grid(True, axis="x", color="#edf2f7", lw=1.0)
axR.set_axisbelow(True)
axR.set_title("把最后一排摊开：整排都在词表上归一", fontsize=11.8, color=INK, pad=10)

figC.text(0.655, 0.135,
          f"50257 个数之和 = {p.sum():.3f}；前三名吃掉 {p[:3].sum()*100:.0f}%，\n"
          f"剩下 {V - len(cand)} 个 token 合起来还有 {rest*100:.0f}%。",
          fontsize=9.8, color=GREY, linespacing=1.6)
figC.suptitle("语言模型是一台 token 概率机：上文进，词表上的整排概率出",
              fontsize=15, color=INK, weight="bold", y=0.985)

for ext in ("png", "svg"):
    path = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\lm-machine." + ext
    figC.savefig(path, dpi=160, bbox_inches="tight", facecolor="white")
    print("saved:", path)
