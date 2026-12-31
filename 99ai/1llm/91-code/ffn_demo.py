# -*- coding: utf-8 -*-
r"""FFN：那个把 768 撑到 3072 再压回来的矩阵

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" ffn_demo.py
"""
import math
import sys

import numpy as np

sys.stdout.reconfigure(encoding="utf-8")

D, D_FF = 768, 3072


def gelu(x):
    return 0.5 * x * (1.0 + math.erf(x / math.sqrt(2.0)))


def relu(x):
    return max(0.0, x)


def main():
    fc_w = D * D_FF
    fc_b = D_FF
    proj_w = D_FF * D
    proj_b = D
    ffn = fc_w + fc_b + proj_w + proj_b
    attn = 2_362_368
    per_layer = 7_087_872
    total = 124_439_808

    print("=" * 68)
    print("1. FFN 的参数")
    print("=" * 68)
    print(f"  放大   {D} × {D_FF} = {fc_w:>10,}   偏置 {fc_b:,}")
    print(f"  压回   {D_FF} × {D} = {proj_w:>10,}   偏置 {proj_b:,}")
    print(f"  FFN 合计           = {ffn:>10,}")
    print(f"  同一层注意力        = {attn:>10,}")
    print(f"  比值 FFN / 注意力   = {ffn/attn:>10.3f}")
    print(f"  每层合计            = {per_layer:>10,}   FFN 占 {ffn/per_layer*100:.1f}%")
    print(f"  12 层 FFN           = {ffn*12:>10,}   占全模型 {ffn*12/total*100:.1f}%")
    print()
    print(f"  中间宽度换成 2 倍（1536）：{D*1536*2 + 1536 + D:>10,}（少一半）")
    print(f"  中间宽度换成 8 倍（6144）：{D*6144*2 + 6144 + D:>10,}（多一倍）")

    print()
    print("=" * 68)
    print("2. 它是不是真的“每个位置各算一次、互不相干”")
    print("=" * 68)
    rng = np.random.default_rng(0)
    X = rng.normal(size=(4, D))
    W1 = rng.normal(size=(D, D_FF)) / np.sqrt(D)
    b1 = rng.normal(size=D_FF) * 0.1
    W2 = rng.normal(size=(D_FF, D)) / np.sqrt(D_FF)
    b2 = rng.normal(size=D) * 0.1

    H_all = X @ W1 + b1
    H_row = np.stack([X[i] @ W1 + b1 for i in range(4)])
    out_all = H_all @ W2 + b2
    out_row = np.stack([(X[i] @ W1 + b1) @ W2 + b2 for i in range(4)])
    print(f"  一次性整批算 vs 逐行单独算，第一层相同吗：{np.allclose(H_all, H_row)}")
    print(f"  输出相同吗：{np.allclose(out_all, out_row)}")
    print(f"  差的最大绝对值：{np.abs(out_all - out_row).max():.2e}")
    print("  结论：FFN 里位置之间没有任何乘法——第 3 行算出来的数，与第 1 行是什么无关。")

    print()
    print("=" * 68)
    print("3. 中间那层非线性：GeLU 长什么样")
    print("=" * 68)
    print(f"  {'x':>6} {'ReLU':>10} {'GeLU':>10}")
    for x in (-3, -2, -1, -0.5, 0, 0.5, 1, 2, 3):
        print(f"  {x:>6.1f} {relu(x):>10.4f} {gelu(x):>10.4f}")
    print("  ReLU 在 0 处一刀切；GeLU 在负半轴留一点点负值，0 附近是平滑过渡。")

    print()
    print("=" * 68)
    print("4. 它比注意力贵多少（算力，不是参数）")
    print("=" * 68)
    print("  每层每个 token：")
    print(f"    FFN     2 × {D} × {D_FF} × 2 方向 = {2*D*D_FF*2:>12,} 次乘加（与 n 无关）")
    print(f"    注意力  投影 8d² = {8*D*D:>12,}；另外还有 4·n·d 那一项要乘 n")
    print(f"  n 多大时注意力追上 FFN：解 4·n·d = 16·d² → n = 4d = {4*D}")
    for n in (512, 2048, 3072, 8192, 32768):
        attn = 8 * n * D * D + 4 * n * n * D
        ffn_c = 16 * n * D * D
        print(f"    n = {n:>6}：注意力 {attn/1e9:>8.2f} GFLOP，FFN {ffn_c/1e9:>8.2f} GFLOP，"
              f"注意力是 FFN 的 {attn/ffn_c:.2f} 倍")


if __name__ == "__main__":
    main()
