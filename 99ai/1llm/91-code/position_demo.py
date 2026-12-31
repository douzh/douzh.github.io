# -*- coding: utf-8 -*-
r"""10-llm-basics/03 位置编码：四种方案的实测数字

1. 正弦编码：d = 8 各位置的向量、波长、位置间余弦
2. 可学习位置表：参数量与超长时的死区
3. ALiBi：8 头斜率、4×4 惩罚矩阵、softmax 之后的样子
4. T5 相对位置桶：距离 → 桶号
5. RoPE：d = 8 的四条频率、同距离不同绝对位置、32768 转了多少圈

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" position_demo.py
"""
import numpy as np

np.set_printoptions(precision=3, suppress=True, linewidth=110)


def softmax(z):
    z = z - z.max(axis=-1, keepdims=True)
    e = np.exp(z)
    return e / e.sum(axis=-1, keepdims=True)


# ==================== 1. 正弦编码 ====================
print("=" * 70)
print("1. 正弦编码：d = 8，位置 0..5 的向量")
print("   偶数维 sin(pos / 10000^(2i/d))，奇数维 cos(同一分母)")
print()

d = 8
def sinusoid(pos, d=8, base=10000.0):
    v = np.zeros(d)
    for i in range(d // 2):
        denom = base ** (2 * i / d)
        v[2 * i] = np.sin(pos / denom)
        v[2 * i + 1] = np.cos(pos / denom)
    return v

P = np.array([sinusoid(p) for p in range(6)])
for p in range(6):
    print("  pos=%d  %s" % (p, np.array2string(P[p], precision=3, suppress_small=False)))

print()
print("  每一对维度的波长（走一整圈的 pos 跨度 = 2π × 分母）：")
for i in range(d // 2):
    denom = 10000 ** (2 * i / d)
    print("    第 %d 对（维 %d,%d）：分母 %10.1f  波长 %9.1f 个位置"
          % (i, 2 * i, 2 * i + 1, denom, 2 * np.pi * denom))

print()
print("  位置之间的余弦（只跟距离有关，跟绝对位置无关）：")
Pn = P / np.linalg.norm(P, axis=1, keepdims=True)
C = Pn @ Pn.T
print("  距离 1 的余弦：", np.round([C[p, p + 1] for p in range(5)], 3))
print("  距离 2 的余弦：", np.round([C[p, p + 2] for p in range(4)], 3))
print("  距离 3 的余弦：", np.round([C[p, p + 3] for p in range(3)], 3))
print("  pos0 与 pos0..5：", np.round(C[0], 3))

# ==================== 2. 可学习位置表 ====================
print()
print("=" * 70)
print("2. 可学习位置嵌入：一张 L × d 的表")
for L, dd, name in [(512, 768, "BERT-base"), (1024, 768, "GPT-2 small")]:
    print("  %-12s %d × %d = %s 个参数" % (name, L, dd, format(L * dd, ",")))
print("  正弦编码：0 个参数（全是公式算出来的）")
print("  训练 1024、推理要第 1025 个位置时：这张表只有 1024 行，第 1025 行不存在。")

# ==================== 3. ALiBi ====================
print()
print("=" * 70)
print("3. ALiBi：给注意力分数减 m × |i − j|")
H = 8
slopes = [2 ** (-8 * h / H) for h in range(1, H + 1)]
print("  8 个头的斜率 m（从头 1 到头 8）：")
print("   ", "  ".join("%.4f" % s for s in slopes))
print("    即 1/2, 1/4, 1/8, ..., 1/256")

n = 6
m = 0.5
bias = -m * np.abs(np.subtract.outer(np.arange(n), np.arange(n)))
print()
print("  头 1（m = 0.5）在 6 个位置上的惩罚矩阵（0 是自己，越负越远）：")
bb = np.round(bias, 2)
bb[bb == 0] = 0.0
print(bb)

row = bias[-1]   # 最后一个位置看前 5 个 + 自己
print()
print("  最后一个位置那一行：距离 5,4,3,2,1,0 → 惩罚 %s" % np.round(row, 2))
print("  假设原始分数全是 0（完全不知道该看谁）：")
print("    没有 ALiBi 时权重：", np.round(softmax(np.zeros(n)), 3))
print("    加 ALiBi 后权重：  ", np.round(softmax(row), 3))
print("  → 距离一远，配额就被压下去，模型被迫优先看近处。")

# ==================== 4. T5 相对位置桶 ====================
print()
print("=" * 70)
print("4. T5 的相对位置桶：32 个桶，前 16 个一格一个，之后对数增长")
def t5_bucket(dist, num_buckets=32, max_dist=128):
    half = num_buckets // 2
    if dist < half:
        return dist
    ret = half + int(np.log(dist / half) / np.log(max_dist / half) * (num_buckets - half))
    return min(ret, num_buckets - 1)

print("  距离 :", " ".join("%3d" % x for x in [0, 1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 32, 64, 128]))
print("  桶号 :", " ".join("%3d" % t5_bucket(x) for x in [0, 1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 32, 64, 128]))
print("  → 近处精确、远处粗糙：语言里“隔 1 个”和“隔 2 个”必须分清，“隔 80 个”和“隔 90 个”无所谓。")

# ==================== 5. RoPE ====================
print()
print("=" * 70)
print("5. RoPE：d = 8 → 4 个二维平面，各自的角速度 θ")
thetas = [10000 ** (-2 * i / d) for i in range(1, d // 2 + 1)]
for i, th in enumerate(thetas, 1):
    print("    平面 %d：θ = %.6f rad/位置   （转一整圈需要 %.1f 个位置）"
          % (i, th, 2 * np.pi / th))

print()
print("  同一距离、不同绝对位置，内积必须一样：")
for m_, n_ in [(0, 2), (100, 102), (5000, 5002)]:
    vals = [np.cos((n_ - m_) * th) for th in thetas]
    print("    m=%5d, n=%5d（距离 2）：cos 值 %s  平均 %.4f"
          % (m_, n_, np.round(vals, 4), np.mean(vals)))

print()
print("  距离变大，四个平面的 cos 怎么走（这就是“远程衰减”）：")
print("  距离 :", " ".join("%6d" % x for x in [1, 2, 4, 8, 16, 32, 64, 128]))
for i, th in enumerate(thetas, 1):
    print("  平面%d:" % i, " ".join("%6.3f" % np.cos(x * th) for x in [1, 2, 4, 8, 16, 32, 64, 128]))
print("  平均 :", " ".join("%6.3f" % np.mean([np.cos(x * th) for th in thetas]) for x in [1, 2, 4, 8, 16, 32, 64, 128]))

print()
print("  位置 32768 时各平面转了多少圈：")
for i, th in enumerate(thetas, 1):
    turns = 32768 * th / (2 * np.pi)
    print("    平面 %d：%8.2f 圈   → cos(32768×θ) = %+.3f"
          % (i, turns, np.cos(32768 * th)))
print("  → 高频平面已经绕了上百圈，看到的图案和近距离时一模一样，绝对位置信息彻底失效。")
