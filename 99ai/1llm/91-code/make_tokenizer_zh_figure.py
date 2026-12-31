# -*- coding: utf-8 -*-
"""中英同义句在三种词表下的 token 数对比（数字全部来自 tiktoken 实测）"""
import os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
plt.rcParams["axes.unicode_minus"] = False

INK = "#333333"
BLUE = "#4C78A8"
RED = "#C0392B"
GREY = "#999999"

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"

# tiktoken 实测（中, 英）
DATA = {
    "r50k_base": {"label": "GPT-2（词表 50257，以英文为主）",
                  "vals": [(15, 8), (22, 8), (65, 28)]},
    "cl100k_base": {"label": "GPT-3.5 / 4（cl100k，100k）",
                    "vals": [(7, 8), (12, 8), (32, 29)]},
    "o200k_base": {"label": "GPT-4o（o200k，200k）",
                   "vals": [(7, 8), (6, 7), (24, 29)]},
}

fig, axes = plt.subplots(1, 3, figsize=(13.2, 4.6), sharey=True)
fig.subplots_adjust(left=0.075, right=0.985, top=0.78, bottom=0.26, wspace=0.14)

for ax, (key, d) in zip(axes, DATA.items()):
    xs = [0, 1, 2]
    w = 0.34
    zh = [v[0] for v in d["vals"]]
    en = [v[1] for v in d["vals"]]
    b1 = ax.bar([x - w / 2 for x in xs], zh, w, color=RED, alpha=0.88, label="中文")
    b2 = ax.bar([x + w / 2 for x in xs], en, w, color=BLUE, alpha=0.88, label="英文译文")
    for bars in (b1, b2):
        for r in bars:
            ax.text(r.get_x() + r.get_width() / 2, r.get_height() + 1.0,
                    f"{int(r.get_height())}", ha="center", va="bottom",
                    fontsize=9.5, color=INK)
    ax.set_xticks(xs)
    ax.set_xticklabels(["句一", "句二", "句三"], fontsize=10)
    ax.set_title(d["label"], fontsize=11, color=INK, pad=9)
    ax.set_ylim(0, 78)
    ax.grid(axis="y", color="#E5E5E5", lw=0.8)
    ax.set_axisbelow(True)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color("#CCCCCC")

axes[0].set_ylabel("token 数", fontsize=10.5, color=INK)
axes[0].legend(loc="upper left", fontsize=9.5, frameon=False)

fig.suptitle("同一句话要花几个 token：贵不贵由词表覆盖度决定，不由中文本身决定",
             fontsize=15, y=0.945, color="#222222")

fig.text(0.5, 0.135,
         "句一「北京是中国的首都。」　句二「人工智能正在改变世界。」　句三「明天下午三点，我们在三号会议室过一遍这版方案，主要看接口和权限。」",
         ha="center", fontsize=8.8, color=GREY)
fig.text(0.5, 0.075,
         "每组的英文是同一意思的译文。左：中文 token 是英文的 1.9~2.8 倍；中：0.9~1.5 倍，已接近持平；右：0.83~0.88 倍，中文反而更省。",
         ha="center", fontsize=8.8, color=GREY)
fig.text(0.5, 0.018,
         "数据：tiktoken 实测输出（r50k_base / cl100k_base / o200k_base）",
         ha="center", fontsize=8.2, color=GREY)

fig.savefig(os.path.join(OUT, "tokenizer-zh-cost.png"), dpi=150)
fig.savefig(os.path.join(OUT, "tokenizer-zh-cost.svg"))
print("saved:", os.path.join(OUT, "tokenizer-zh-cost.png"))
