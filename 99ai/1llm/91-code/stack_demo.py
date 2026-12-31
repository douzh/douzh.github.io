# -*- coding: utf-8 -*-
r"""残差与 LayerNorm：为什么 96 层能叠起来

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" stack_demo.py
"""
import sys

import numpy as np

sys.stdout.reconfigure(encoding="utf-8")

D = 256          # 实验用 256 维，省时间；结论与 768 一样
EPS = 1e-5


def ln(x, eps=EPS):
    return (x - x.mean()) / (x.std() + eps)


def main():
    rng = np.random.default_rng(0)

    print("=" * 68)
    print("1. LayerNorm 把那一行数压成什么")
    print("=" * 68)
    x = rng.normal(size=D) * 3.7 + 1.9
    y = ln(x)
    print(f"  进来：均值 {x.mean():>8.3f}   标准差 {x.std():>8.3f}   最大 {x.max():>8.3f}")
    print(f"  出去：均值 {y.mean():>8.6f}   标准差 {y.std():>8.6f}   最大 {y.max():>8.3f}")
    print(f"  形状没变，还是 {D} 个数；变的只是尺度和位置。")
    print("  注意：它是拿“这一行自己的”均值和标准差去除，不看别的 token，也不看别的样本。")

    print()
    print("=" * 68)
    print("2. 叠 96 层，向量会变成什么样（四种排布）")
    print("=" * 68)
    L = 96
    Ws = [rng.normal(size=(D, D)) / np.sqrt(D) for _ in range(L)]
    x0 = rng.normal(size=D)

    def run(mode):
        x = x0.copy()
        stds, prev, coss = [x.std()], x.copy(), []
        for W in Ws:
            if mode == "plain":          # 没有残差：每层整个重写一遍
                x = W @ x
            elif mode == "res":          # 有残差，没有归一
                x = x + W @ x
            elif mode == "pre":          # Pre-LN：先归一，再进子层，结果加回原支路
                x = x + W @ ln(x)
            elif mode == "post":         # Post-LN：先加残差，再整体归一
                x = ln(x + W @ x)
            stds.append(x.std())
            coss.append(float(prev @ x / (np.linalg.norm(prev) * np.linalg.norm(x))))
            prev = x.copy()
        return np.array(stds), np.array(coss)

    print(f"  {'排布':<22}{'第 12 层 std':>14}{'第 96 层 std':>14}{'相邻层余弦':>12}")
    res = {}
    for mode, name in [("plain", "没有残差"), ("res", "残差、无归一"),
                       ("pre", "Pre-LN（残差+先归一）"), ("post", "Post-LN（先加+归一）")]:
        stds, coss = run(mode)
        res[mode] = (stds, coss)
        print(f"  {name:<22}{stds[12]:>14.3g}{stds[96]:>14.3g}{coss.mean():>12.3f}")
    print("  读法：没有残差时尺度勉强守住，但相邻层余弦≈0——每层把上一层的成果整个洗掉；")
    print("        有残差时相邻层余弦接近 1，上一层的东西原样还在，只是被加了一点新内容。")
    print("        没有归一时 std 会一路涨（96 层后到 1e10 量级），所以残差必须配归一。")

    print()
    print("=" * 68)
    print("3. 前向敏感度：输入抖一点点，96 层之后输出抖多少")
    print("=" * 68)
    eps = 1e-4 * rng.normal(size=D)

    def forward(mode, x):
        for W in Ws:
            if mode == "plain":
                x = W @ x
            elif mode == "pre":
                x = x + W @ ln(x)
            elif mode == "post":
                x = ln(x + W @ x)
        return x

    base = {m: forward(m, x0) for m in ("plain", "pre", "post")}
    print(f"  {'排布':<22}{'扰动放大倍数':>16}")
    for mode, name in [("plain", "没有残差"), ("pre", "Pre-LN"), ("post", "Post-LN")]:
        d_out = np.linalg.norm(forward(mode, x0 + eps) - base[mode])
        print(f"  {name:<22}{d_out/np.linalg.norm(eps):>16.4f}")
    print("  这就是反向传播要面对的东西：输出对输入的敏感度，反过来就是梯度回传的放大倍数。")
    print("  Post-LN 每层都把尺度钉回 1，扰动在 96 次归一里被反复稀释；Pre-LN 有一条恒等支路，")
    print("  扰动原样穿过 96 层——所以 Pre-LN 训深层时不用那么小心地暖启动。")

    print()
    print("=" * 68)
    print("4. 归一化层的参数账（GPT-2 small）")
    print("=" * 68)
    d, n_layer = 768, 12
    print(f"  每个 LayerNorm：γ {d} + β {d} = {2*d:,}")
    print(f"  每层两个（注意力前、FFN 前）：{2*2*d:,}")
    print(f"  12 层 + 最后一层 = {(n_layer+1)*2*2*d:,}")
    print(f"  占全模型 124,439,808 的 {(n_layer+1)*2*2*d/124439808*100:.3f}%")
    print("  几乎不占参数，但少了它，上面那 1.24 亿个参数一个都训不动。")


if __name__ == "__main__":
    main()
