# -*- coding: utf-8 -*-
r"""上下文一长为什么贵：n² 的算力、n 的显存、和过不去的三道坎

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" context_cost_demo.py
"""
import sys

sys.stdout.reconfigure(encoding="utf-8")

D, N_LAYER, N_HEAD = 768, 12, 12


def attn_flops(n, d=D):
    """每层注意力的乘加次数：投影 8nd² + 分数与加权 4n²d"""
    return 8 * n * d * d + 4 * n * n * d


def ffn_flops(n, d=D):
    """每层 FFN：2 × 2 × n × d × 4d，随 n 线性"""
    return 16 * n * d * d


def main():
    print("=" * 68)
    print("1. 每层算力：注意力的 n² 项 vs FFN 的 n 项")
    print("=" * 68)
    print(f"  {'n':>7}{'表乘表 4n²d':>15}{'投影 8nd²':>13}{'FFN 16nd²':>13}{'注意力占这层':>14}")
    for n in (512, 2048, 3072, 8192, 32768, 131072):
        a, f = attn_flops(n), ffn_flops(n)
        table_part = 4 * n * n * D
        proj_part = 8 * n * D * D
        print(f"  {n:>7}{table_part/1e9:>12.2f} GF{proj_part/1e9:>10.2f} GF"
              f"{f/1e9:>10.2f} GF{a/(a+f)*100:>13.1f}%")
    print("  01 篇引的 12.88 GFLOP/层就是 n=2048 那一行的“表乘表”")
    print(f"  两者相等的位置：n = 4d = {4*D}（再长，注意力就是大头）")

    print()
    print("=" * 68)
    print("2. n 翻倍，各项涨几倍")
    print("=" * 68)
    print(f"  {'项':<26}{'n=2048':>12}{'n=8192':>12}{'倍数':>8}")
    rows = [
        ("注意力算力（4n²d）", lambda n: 4 * n * n * D, True),
        ("FFN 算力（16nd²）", lambda n: 16 * n * D * D, False),
        ("KV cache 大小（2·L·n·d）", lambda n: 2 * N_LAYER * n * D, False),
        ("注意力分数矩阵（n²·h）", lambda n: n * n * N_HEAD, True),
    ]
    for name, fn, _ in rows:
        v1, v2 = fn(2048), fn(8192)
        print(f"  {name:<26}{v1:>12,}{v2:>12,}{v2/v1:>8.1f}")

    print()
    print("=" * 68)
    print("3. KV cache 到底多大（单条请求，float16）")
    print("=" * 68)
    print(f"  每个 token 每层要存 K 和 V 各 {D} 个数：2 × {N_LAYER} × {D} = "
          f"{2*N_LAYER*D:,} 个数 = {2*N_LAYER*D*2/1024:.0f} KiB")
    for n in (2048, 8192, 32768, 131072):
        b = 2 * N_LAYER * n * D * 2
        print(f"  n = {n:>7}：{b/1024/1024:>9.1f} MiB"
              f"（batch 32 时 {b*32/1024/1024/1024:>6.2f} GiB）")

    print()
    print("=" * 68)
    print("4. 那张 n×n 的分数表本身也吃显存")
    print("=" * 68)
    print("  12 个头、float16、四个张量（分数、softmax 结果、及其备份）大概按 4 份算：")
    for n in (2048, 8192, 32768):
        per = 4 * N_HEAD * n * n * 2
        print(f"  n = {n:>7}：{per/1024/1024:>9.1f} MiB  ← 这还只是一层、一条请求")
    print("  这就是 FlashAttention 要解决的问题：不把整张表存下来，分块算完就扔。")

    print()
    print("=" * 68)
    print("5. 三道坎，各有各的数字")
    print("=" * 68)
    print("  坎一 训练长度：模型只见过 2048 长度的数据，直接喂 8192，位置编码没见过的格子")
    print("       要给多少权重，模型没学过——所以要长上下文继续训练。")
    print("  坎二 位置外推：正弦/RoPE 的共同问题是“超出训练过的位置范围”后角度分布变了。")
    print("       RoPE 的圈数：d=64、n=8192 时高频维已经转了 8192/(2π) ≈ 1303 圈。")
    print("  坎三 用得上的长度：把关键信息放在 4096 长度窗口的正中间，很多模型的召回率")
    print("       明显低于放在开头或结尾（“lost in the middle”）。窗口开得下 ≠ 用得上。")
    print()
    print("  一句话：n 从 2048 到 8192 是 4 倍长度，注意力算力 16 倍、KV cache 4 倍、")
    print("  而“真的用上”的那部分，往往比 4 倍少得多。")


if __name__ == "__main__":
    main()
