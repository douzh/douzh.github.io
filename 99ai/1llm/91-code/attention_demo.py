# -*- coding: utf-8 -*-
r"""20-transformer/01、02 两篇的真实数字：注意力到底在算什么

跑法（本机唯一的 python）：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" attention_demo.py

产出四组数：
1. 一个 4 token、d=8 的小例子：分数 → 除以 √d → softmax 权重（全篇手算就照这个走）
2. 不除 √d 时，分数标准差随 d 怎么长（√d），以及 softmax 因此多快饱和
3. 除 √d 之后，不同 d 的 softmax 表现是否一致
4. 多头到底加不加参数（h=12、d=768、每头 64 的手算）
"""
import numpy as np

np.set_printoptions(precision=3, suppress=True)
LINE = "=" * 68


def softmax(z, axis=-1):
    z = z - z.max(axis=axis, keepdims=True)
    e = np.exp(z)
    return e / e.sum(axis=axis, keepdims=True)


# ==================== 1. 4 个 token 的小例子 ====================
print(LINE)
print("1. 一个小例子：4 个 token、d = 8")
tokens = ["猫", "追", "狗", "。"]
d, n = 8, 4
rng = np.random.default_rng(7)
X = rng.normal(size=(n, d)) / np.sqrt(d)   # 让每个 token 的向量长度为 1 量级
Wq, Wk, Wv = (rng.normal(size=(d, d)) for _ in range(3))
Q, K, V = X @ Wq, X @ Wk, X @ Wv

S = Q @ K.T
print("\n原始分数 QK^T（4 × 4）：")
print(S)
print("这一组的分数标准差：%.3f   （只有 16 个样本，估计很不稳；稳定的统计看第 2 节）" % S.std())

Ss = S / np.sqrt(d)
print("\n除以 √d 之后：")
print(Ss)

A = softmax(Ss)
print("\nsoftmax 权重（4 × 4，每一行是一份“把注意力分给谁”的配额）：")
print(A)
print("每行的和：", A.sum(axis=1), "  ← 必须全是 1")
print("每一行最大的那一格：", A.max(axis=1), "  最小的：", A.min(axis=1))

# 加权求和：用第一行（“猫”的分身）演示
out0 = A[0] @ V
print("\n“猫”这一行的输出向量 = 0.xxx·v(猫) + 0.xxx·v(追) + …：")
print("  权重    ", A[0])
print("  结果    ", out0)
print("  形状    ", out0.shape, "  ← 还是 d 个数，和输入一样长")

# ==================== 2. 不除 √d：分数随 d 变宽 ====================
print(LINE)
print("2. 不除 √d，分数的标准差随 d 怎么长（每个 d 采 4000 组，5 个候选）")


def probe(d, scale, n_cand=5, trials=4000):
    r = np.random.default_rng(0)
    q = r.normal(size=(trials, d))
    k = r.normal(size=(trials, n_cand, d))
    s = np.einsum("td,tcd->tc", q, k)
    if scale:
        s = s / np.sqrt(d)
    a = softmax(s)
    ent = -(a * np.log(a)).sum(axis=1)
    return s.std(), a.max(axis=1).mean(), ent.mean()


print("\n%-8s %-12s %-14s %-12s %-10s" % ("d", "分数标准差", "最大权重(均值)", "熵(均值)", "缩放"))
for d in (8, 64, 768, 4096):
    sd0, mx0, ent0 = probe(d, False)
    sd1, mx1, ent1 = probe(d, True)
    print("%-8d %-12.3f %-14.3f %-12.3f %-10s" % (d, sd0, mx0, ent0, "否"))
    print("%-8d %-12.3f %-14.3f %-12.3f %-10s" % (d, sd1, mx1, ent1, "是"))
print("\n参照：5 个候选完全平均时，熵 = ln5 = %.3f，最大权重 = 0.200" % np.log(5))

# ==================== 3. 极端情形：d 很大又不缩放 ====================
print(LINE)
print("3. d = 768 不缩放时，softmax 有多接近“只挑一个”")
print("   上面表里那一行的最大权重和熵就是答案：权重→1，熵→0。")
print("   后果：别的位置拿到的权重几乎是 0，梯度也几乎是 0——学不动。")

# ==================== 4. 多头加不加参数 ====================
print(LINE)
print("4. 多头到底加不加参数")
d, h = 768, 12
head = d // h
single = 3 * d * d
multi = h * 3 * d * head
print("单头（3 个 d×d 矩阵）：      %d" % single)
print("12 头（每头 3 个 d×%d 矩阵）：%d" % (head, multi))
print("相等吗：", multi == single, " ← 多头只是把这笔预算切成 h 份花")
print("每个头负责的宽度：%d  维（原文 02 篇说的“每头宽度 64/128”就是这个数）" % head)
print("每个头的分数矩阵还是 4×4（n × n），跟头的宽度无关")

# ==================== 5. 计算量 ====================
print(LINE)
print("5. 一句话有多贵（单层、单个头加起来的总量级）")
for L in (512, 2048, 8192, 32768):
    flops = 4 * L * L * d          # QK^T 与 A·V 各 2·n²·d
    print("n = %6d  注意力乘加 ≈ %.2f GFLOP/层  （n² 涨 4 倍，这里就涨 4 倍）" % (L, flops / 1e9))
print("\n注意：n 翻一倍 → 这一项 ×4；序列越长，注意力越先成为瓶颈（对比：FFN 那一项只随 n 线性涨）。")
