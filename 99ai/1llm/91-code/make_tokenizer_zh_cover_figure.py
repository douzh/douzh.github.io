# -*- coding: utf-8 -*-
"""六个词表：汉字 token 占比 vs 中英同句 token 比（全部实测）"""
import os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"
INK = "#333333"
GREY = "#8C8C8C"
RED = "#C0392B"
BLUE = "#4C78A8"
GREEN = "#2E8B57"

# 名称, 词表大小, 汉字 token 占比(%), 中/英 token 比（三句均值）
DATA = [
    ("bert-base-chinese", 21128, 69.3, 0.87),
    ("Qwen2.5（151k）", 151643, 16.9, 0.64),
    ("o200k / GPT-4o", 200019, 3.8, 0.86),
    ("Llama 3（128k）", 128000, 3.5, 0.89),
    ("cl100k / GPT-3.5", 100277, 0.9, 1.16),
    ("r50k / GPT-2", 50257, 0.1, 2.32),
]

names = [d[0] for d in DATA]
share = [d[2] for d in DATA]
ratio = [d[3] for d in DATA]
ys = list(range(len(DATA)))[::-1]

fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12.6, 4.3), sharey=True)
fig.subplots_adjust(left=0.235, right=0.975, top=0.80, bottom=0.235, wspace=0.10)

b1 = ax1.barh(ys, share, color=BLUE, alpha=0.88, height=0.55)
for y, v in zip(ys, share):
    ax1.text(v + 1.2, y, f"{v}%", va="center", fontsize=9.5, color=INK)
ax1.set_xlim(0, 82)
ax1.set_title("词表里有多少个 token 含汉字", fontsize=11.5, color=INK, pad=9)
ax1.set_xlabel("占词表百分比", fontsize=10, color=INK)
ax1.grid(axis="x", color="#E8E8E8", lw=0.8)
ax1.set_axisbelow(True)

colors = [GREEN if v < 1 else RED for v in ratio]
b2 = ax2.barh(ys, ratio, color=colors, alpha=0.88, height=0.55)
for y, v in zip(ys, ratio):
    ax2.text(v + 0.05, y, f"{v:.2f}", va="center", fontsize=9.5, color=INK)
ax2.axvline(1.0, color=GREY, lw=1.2, ls="--")
ax2.text(1.42, 3.95, "虚线 1.0 = 中英持平", fontsize=8.6, color=GREY, va="center")
ax2.set_xlim(0, 2.7)
ax2.set_title("同一句意思：中文 token ÷ 英文 token（越低越省）", fontsize=11.5, color=INK, pad=9)
ax2.set_xlabel("比值", fontsize=10, color=INK)
ax2.grid(axis="x", color="#E8E8E8", lw=0.8)
ax2.set_axisbelow(True)

ax1.set_yticks(ys)
ax1.set_yticklabels(names, fontsize=10.5)
for ax in (ax1, ax2):
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color("#CCCCCC")

fig.suptitle("以中文为主，不等于中文更省：汉字 token 占比最高的词表，压缩率并非最好",
             fontsize=14.5, y=0.955, color="#222222")
fig.text(0.5, 0.075,
         "三句互为译文的中英文（北京是中国的首都。／人工智能正在改变世界。／明天下午三点，我们在三号会议室过一遍这版方案，主要看接口和权限。）",
         ha="center", fontsize=8.6, color=GREY)
fig.text(0.5, 0.022,
         "词表来自 tiktoken（r50k/cl100k/o200k）、bert-base-chinese 的 vocab.txt、Qwen2.5 与 Llama 3 的 tokenizer.json；汉字判定按 token 解码后是否含 U+4E00–U+9FFF。",
         ha="center", fontsize=8.2, color=GREY)

fig.savefig(os.path.join(OUT, "tokenizer-zh-cover.png"), dpi=150)
fig.savefig(os.path.join(OUT, "tokenizer-zh-cover.svg"))
print("saved")
