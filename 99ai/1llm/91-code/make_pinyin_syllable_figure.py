# -*- coding: utf-8 -*-
"""汉语读音层：400 个无调音节 vs 6763 个常用汉字（全部按 pypinyin 字典实算）"""
import os
import unicodedata
from collections import Counter

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter
from pypinyin.pinyin_dict import pinyin_dict

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"
INK = "#333333"
GREY = "#8C8C8C"
RED = "#C0392B"
BLUE = "#4C78A8"
GREEN = "#2E8B57"


def strip_tone(s):
    """去掉声调符号，保留 ü（转写为 v）"""
    out = []
    for ch in unicodedata.normalize("NFD", s):
        if ch == "\u0308":
            out.append("v")
        elif unicodedata.combining(ch):
            continue
        else:
            out.append(ch)
    return "".join(out)


def gb2312_chars():
    chars = set()
    for hi in range(0xB0, 0xF8):
        for lo in range(0xA1, 0xFF):
            try:
                chars.add(bytes([hi, lo]).decode("gb2312"))
            except UnicodeDecodeError:
                pass
    return chars


GB = gb2312_chars()

# 每个常用字只取主读音（第一个读音）
cnt = Counter()
all_syl = set()
for cp, value in pinyin_dict.items():
    ch = chr(cp)
    for one in value.split(","):
        one = one.strip()
        if one:
            all_syl.add(strip_tone(one))
    if ch in GB:
        cnt[strip_tone(value.split(",")[0].strip())] += 1

N_SYL = len(cnt)              # 400
N_CHAR = sum(cnt.values())    # 6763
N_WIDE = len(all_syl)         # 含叹词、方言字的更宽口径
MEDIAN = sorted(cnt.values())[len(cnt) // 2]
TOP = cnt.most_common(5)

print("常用字音节数:", N_SYL)
print("常用字总数:", N_CHAR)
print("宽口径音节数:", N_WIDE)
print("中位数:", MEDIAN, "| 只承载 1 个字的音节:", sum(1 for v in cnt.values() if v == 1))
print("前五:", TOP)

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12.6, 4.6))
fig.subplots_adjust(left=0.185, right=0.965, top=0.78, bottom=0.26, wspace=0.26)

# ---- 左：三个离散词表的规模（对数轴）----
rows = [
    ("汉语读音（不分声调）", N_SYL, GREEN),
    ("常用汉字（6763 字）", N_CHAR, BLUE),
    ("GPT-4o 的 token 词表", 200019, GREY),
]
ys = list(range(len(rows)))[::-1]
vals = [r[1] for r in rows]
ax1.barh(ys, vals, color=[r[2] for r in rows], alpha=0.88, height=0.5)
ax1.set_xscale("log")
ax1.set_xlim(100, 800000)
ax1.xaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{int(v):,}"))
for y, (name, v, _) in zip(ys, rows):
    ax1.text(v * 1.25, y, f"{v:,}", va="center", fontsize=11.5, color=INK, fontweight="bold")
ax1.set_yticks(ys)
ax1.set_yticklabels([r[0] for r in rows], fontsize=10.8)
ax1.set_title("三张“词表”的格子数（对数轴）", fontsize=11.5, color=INK, pad=9)
ax1.set_xlabel("有多少个不同的格子", fontsize=10, color=INK)
ax1.grid(axis="x", color="#E8E8E8", lw=0.8)
ax1.set_axisbelow(True)

# ---- 右：400 个音节各自扛多少个字 ----
counts = sorted(cnt.values(), reverse=True)
bins = list(range(0, 110, 5))
ax2.hist(counts, bins=bins, color=BLUE, alpha=0.85, edgecolor="white", lw=0.8)
ax2.axvline(MEDIAN, color=RED, lw=1.6, ls="--")
ax2.text(MEDIAN + 3, ax2.get_ylim()[1] * 0.66, f"中位数 {MEDIAN} 个字", fontsize=9.6,
         color=RED, va="center",
         bbox=dict(boxstyle="round,pad=0.25", fc="white", ec="none", alpha=0.85))
ax2.annotate(f"ji / yi 各扛 100 多个字", xy=(100, 1.2), xytext=(56, 20),
             fontsize=9.6, color=RED,
             arrowprops=dict(arrowstyle="->", color=RED, lw=1.1))
ax2.set_xlim(0, 110)
ax2.set_title(f"{N_SYL} 个音节怎么分掉 {N_CHAR:,} 个汉字", fontsize=11.5, color=INK, pad=9)
ax2.set_xlabel("一个音节承载的汉字个数", fontsize=10, color=INK)
ax2.set_ylabel("有多少个这样的音节", fontsize=10, color=INK)
ax2.grid(axis="y", color="#E8E8E8", lw=0.8)
ax2.set_axisbelow(True)

for ax in (ax1, ax2):
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color("#CCCCCC")

fig.suptitle("汉语的读音只有 400 个格：所有汉字共用同一套极小的封闭词表",
             fontsize=14.5, y=0.955, color="#222222")
fig.text(0.5, 0.105,
         f"左：左侧对数轴，一格差一个量级。右：最常用音 {TOP[0][0]}（{TOP[0][1]} 字）、{TOP[1][0]}（{TOP[1][1]} 字）"
         f"各扛一百多个字，只有 16 个音节独占一个字。",
         ha="center", fontsize=8.8, color=GREY)
fig.text(0.5, 0.035,
         f"数字由 pypinyin 的汉字-读音字典实算：6763 个 GB2312 常用字各取主读音，去声调后去重得 {N_SYL} 个音节；"
         f"若连叹词、方言字一起收，是 {N_WIDE} 个。",
         ha="center", fontsize=8.2, color=GREY)

fig.savefig(os.path.join(OUT, "pinyin-syllable.png"), dpi=150)
fig.savefig(os.path.join(OUT, "pinyin-syllable.svg"))
print("saved")
