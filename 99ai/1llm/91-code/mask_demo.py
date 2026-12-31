# -*- coding: utf-8 -*-
r"""因果掩码：4×4 一张表遮住上三角，以及它省了什么、贵了什么

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" mask_demo.py
"""
import sys

import numpy as np

sys.stdout.reconfigure(encoding="utf-8")

TOKENS = ["猫", "追", "狗", "。"]
D, N = 8, 4
BIG_NEG = -1e9


def softmax(z, axis=-1):
    z = z - z.max(axis=axis, keepdims=True)
    e = np.exp(z)
    return e / e.sum(axis=axis, keepdims=True)


def main():
    rng = np.random.default_rng(7)
    X = rng.normal(size=(N, D)) / np.sqrt(D)
    Wq, Wk = (rng.normal(size=(D, D)) for _ in range(2))
    S = (X @ Wq) @ (X @ Wk).T / np.sqrt(D)

    np.set_printoptions(precision=3, suppress=True, linewidth=100)

    print("=" * 68)
    print("1. 4 个 token 的分数表（上一节算好的那张，除以 √d 之后）")
    print("=" * 68)
    for i, row in enumerate(S):
        print(f"  {TOKENS[i]} 看别人: {row}")

    print()
    print("=" * 68)
    print("2. 盖上因果掩码：只留“我和我前面”")
    print("=" * 68)
    mask = np.tril(np.ones((N, N), dtype=bool))
    print("  掩码矩阵（True = 允许看）：")
    for i, row in enumerate(mask):
        print("    " + "".join(" 1" if v else " ." for v in row)
              + f"   ← 第 {i} 个位置只能看 {row.sum()} 个")
    S_masked = np.where(mask, S, BIG_NEG)
    print(f"\n  遮住的地方填 {BIG_NEG:.0e}：")
    for i, row in enumerate(S_masked):
        print(f"    {TOKENS[i]}: {np.array2string(row, precision=3, suppress_small=False)}")

    A_masked = softmax(S_masked)
    print("\n  softmax 之后：")
    for i, row in enumerate(A_masked):
        print(f"    {TOKENS[i]}: {row}   行和 = {row.sum():.6f}")
    print("  被遮的格里是 0.000，不是 1e-9——因为 e^(-1e9) 在 float64 里直接是 0。")
    print("  行和仍然是 1：配额只在允许看的那几格里重新分配。")

    print()
    print("=" * 68)
    print("3. 不遮会怎样：第 0 个位置“看到”了它还没见过的字")
    print("=" * 68)
    A_open = softmax(S)
    print(f"  不遮时第 0 行（“猫”）：{A_open[0]}  行和 {A_open[0].sum():.3f}")
    print(f"  它有 {int((A_open[0] > 1e-3).sum())} 个非零配额，其中最大的一份给了"
          f"“{TOKENS[int(A_open[0].argmax())]}”({A_open[0].max():.3f})")
    print("  训练时这一行要预测“追”，而它已经拿到了“追”“狗”“。”的内容——这就是偷看。")

    print()
    print("=" * 68)
    print("4. 白算了多少：训练时 n×n 的表里只有一半有用")
    print("=" * 68)
    for n in (512, 2048, 8192):
        full = n * n
        need = n * (n + 1) // 2
        print(f"  n = {n:>5}：格子 {full:>12,}，真正能用 {need:>12,}，"
              f"浪费 {100*(1-need/full):.2f}%")

    print()
    print("=" * 68)
    print("5. 生成时不一样：一次只需要一行")
    print("=" * 68)
    n_ctx = 2048
    print(f"  上文 {n_ctx} 个 token，要吐出下一个词，只用算最后那一行：")
    print(f"    需要 {n_ctx} 个分数，而不是 {n_ctx*n_ctx:,} 个格子")
    print(f"    与训练时一整块 {n_ctx*n_ctx:,} 相比，是 1/{n_ctx} 的量")
    print("  生成时表是“1 × n”，不是“n × n”——这也是为什么推理比训练便宜得多。")

    print()
    print("=" * 68)
    print("6. 为什么代码里不写 -inf 而写 -1e9（或者一个很大的负数）")
    print("=" * 68)
    for val in (-1e9, -1e4, -float("inf")):
        with np.errstate(invalid="ignore", over="ignore"):
            v16 = np.float16(val)
        print(f"  存进 float16：{val:>12.1e} -> {v16}")
    print("  -1e9 在 float16 里已经溢出成 -inf 了；用 -1e4 是照顾混合精度时的习惯。")
    print("  两种都行，效果一样：exp(-1e4) 与 exp(-inf) 都是 0。")


if __name__ == "__main__":
    main()
