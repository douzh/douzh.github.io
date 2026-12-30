"""生成 08 篇配图：真实跑出来的过拟合曲线（对数纵轴）。

小样本（15 点 + 噪声）+ 过参数化网络（~4.4k 参数），记录训练损失与验证损失。
输出：assets/overfit-curve.png
"""

import math
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import torch
import torch.nn as nn

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

torch.manual_seed(0)

n_train = 15
xs = torch.linspace(0, 1, n_train).unsqueeze(1)
ys = torch.sin(2 * math.pi * xs) + 0.15 * torch.randn_like(xs)

xv = torch.linspace(0, 1, 200).unsqueeze(1)
yv = torch.sin(2 * math.pi * xv)

net = nn.Sequential(
    nn.Linear(1, 64), nn.ReLU(),
    nn.Linear(64, 64), nn.ReLU(),
    nn.Linear(64, 1),
)
opt = torch.optim.Adam(net.parameters(), lr=0.004)
lossf = nn.MSELoss()

n_param = sum(p.numel() for p in net.parameters())
print(f"参数量: {n_param}，训练点: {n_train}")

steps = 3000
hist = []
for step in range(steps + 1):
    opt.zero_grad()
    pred = net(xs)
    loss = lossf(pred, ys)
    loss.backward()
    opt.step()
    if step % 10 == 0:
        with torch.no_grad():
            v = lossf(net(xv), yv).item()
        hist.append((step, loss.item(), v))

s = [h[0] for h in hist]
tr = [h[1] for h in hist]
va = [h[2] for h in hist]

best_i = min(range(len(va)), key=lambda i: va[i])
print(f"验证最低: step {s[best_i]} train {tr[best_i]:.6g} val {va[best_i]:.6g}")
print(f"终点: step {s[-1]} train {tr[-1]:.6g} val {va[-1]:.6g}")

INK = "#1a202c"
GREY = "#4a5568"
BLUE = "#2b6cb0"
RED = "#c53030"

fig, ax = plt.subplots(figsize=(11.4, 5.9), dpi=160)
ax.plot(s, tr, color=BLUE, lw=2.4, label="训练损失（15 个点）")
ax.plot(s, va, color=RED, lw=2.4, label="验证损失（200 个干净点）")

ax.set_yscale("log")
ax.scatter([s[best_i]], [va[best_i]], s=110, color=RED, zorder=5,
           edgecolor="white", linewidth=2)
ax.axvline(s[best_i], ls="--", lw=1.4, color=RED, alpha=0.5)
ax.annotate(f"验证最低点（第 {s[best_i]} 步）\n再练下去，验证只会变差",
            xy=(s[best_i], va[best_i]), xytext=(s[best_i] + 420, va[best_i] * 9),
            fontsize=10.5, color=RED,
            arrowprops=dict(arrowstyle="-|>", color=RED, lw=1.3))

mid = len(s) // 2
ax.annotate(f"训练已经背到 {tr[-1]:.1e}\n验证停在 {va[-1]:.1e}",
            xy=(s[-1] * 0.72, tr[-1]), xytext=(s[-1] * 0.30, tr[-1] * 12),
            fontsize=10, color=GREY,
            arrowprops=dict(arrowstyle="-|>", color="#a0aec0", lw=1.2))

ax.set_xlabel("训练步数", fontsize=11, color=GREY)
ax.set_ylabel("均方误差（对数刻度）", fontsize=11, color=GREY)
ax.set_xlim(0, steps)
ax.set_ylim(1e-7, 1.2)
ax.tick_params(colors=GREY, labelsize=10)
for sp in ["top", "right"]:
    ax.spines[sp].set_visible(False)
for sp in ["left", "bottom"]:
    ax.spines[sp].set_color("#cbd5e0")
ax.grid(True, color="#edf2f7", lw=1.0)
ax.set_axisbelow(True)
ax.legend(fontsize=10, frameon=False, loc="lower left")

ax.set_title("过拟合长什么样：训练损失一路降到极小，验证损失在半路就开始变差",
             fontsize=13.5, color=INK, weight="bold", pad=14)

fig.text(0.5, 0.012,
         f"本机真实跑的：15 个带噪点训练 {n_param} 个参数的网络，验证集是 200 个干净点。训练点比参数少两个数量级，它只能靠“背”。",
         ha="center", fontsize=9.3, color="#718096")

plt.tight_layout(rect=(0, 0.045, 1, 1))
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\overfit-curve.svg",
            bbox_inches="tight", facecolor="white")
plt.savefig(r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets\overfit-curve.png",
            bbox_inches="tight", facecolor="white")
print("saved: assets/overfit-curve.png")
