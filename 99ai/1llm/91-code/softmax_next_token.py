"""
从"床前明月光，"算出"疑是地上霜"：把一个字的概率分布拆开看。

训练一个极小的字符级语言模型，让它见过《静夜思》，然后：
  1. 输入"床前明月光，"，打印每一步的 top-5 候选、logits、softmax 概率
  2. 贪心解码 6 步，看它是否真的吐出"疑是地上霜"
  3. 打印不同温度下的分布变化

笔记 00-foundations/03、04 正文里的数字就是这个脚本的真实输出。

运行：
    & "C:\\Users\\douzh\\.pyenv\\pyenv-win\\versions\\3.12.8\\python.exe" `
      "D:\\mycloud\\0pnbase\\kb-main\\99ai\\1llm\\91-code\\softmax_next_token.py"
"""

import math
import numpy as np
import torch
import torch.nn as nn
import torch.nn.functional as F

SEED = 0
CTX = 16
EMB = 64
HID = 256
EPOCHS = 12

# 目标诗重复得多，干扰诗重复得少。
# "床前明月光，"后面故意混入少量别的接法，让这一步真的有多个候选。
POEMS = [
    ("床前明月光，疑是地上霜。举头望明月，低头思故乡。", 200),
    ("床前明月光，疑是地上雪。举头望明月，低头思故乡。", 22),
    ("床前明月光，照我床前席。举头望明月，低头思故乡。", 18),
    ("白日依山尽，黄河入海流。欲穷千里目，更上一层楼。", 80),
    ("春眠不觉晓，处处闻啼鸟。夜来风雨声，花落知多少。", 80),
    ("空山不见人，但闻人语响。返景入深林，复照青苔上。", 60),
]

PROMPT = "床前明月光，"
N_NEW = 6


def build_corpus():
    lines = [p for p, n in POEMS for _ in range(n)]
    text = "\n".join(lines) + "\n"
    return text


def encode(text):
    chars = sorted(set(text))
    stoi = {c: i for i, c in enumerate(chars)}
    itos = {i: c for c, i in stoi.items()}
    ids = torch.tensor([stoi[c] for c in text], dtype=torch.long)
    return ids, stoi, itos


class TinyLM(nn.Module):
    def __init__(self, V):
        super().__init__()
        self.emb = nn.Embedding(V, EMB)
        self.net = nn.Sequential(
            nn.Linear(CTX * EMB, HID), nn.ReLU(), nn.Linear(HID, V))

    def forward(self, x):
        return self.net(self.emb(x).flatten(1))


def make_dataset(ids):
    n = len(ids) - CTX
    X = torch.stack([ids[i : i + CTX] for i in range(n)])
    Y = ids[CTX : CTX + n]
    return X, Y


def train(model, X, Y, epochs=EPOCHS, bs=256, lr=2e-3):
    torch.manual_seed(SEED)
    opt = torch.optim.Adam(model.parameters(), lr=lr)
    n = len(X)
    for ep in range(1, epochs + 1):
        perm = torch.randperm(n)
        total = 0.0
        for i in range(0, n, bs):
            idx = perm[i : i + bs]
            loss = F.cross_entropy(model(X[idx]), Y[idx])
            opt.zero_grad()
            loss.backward()
            opt.step()
            total += loss.item() * len(idx)
        if ep % 3 == 0 or ep == 1:
            print(f"  epoch {ep:2d}: 训练 PPL = {math.exp(total / n):.3f}")
    return model


def show_distribution(model, ids, itos, V, topn=5, temps=(1.0, 0.5, 2.0)):
    """打印一个窗口之后下一个字的候选分布。"""
    with torch.no_grad():
        logits = model(torch.tensor([ids]))[0]
    for T in temps:
        p = F.softmax(logits / T, dim=-1)
        top = torch.topk(p, topn)
        line = "  ".join(f"{itos[int(i)]} {float(v):.3f}" for v, i in zip(top.values, top.indices))
        print(f"    T={T}: {line}")
    ent = float(-(F.softmax(logits, dim=-1) * torch.log_softmax(logits, dim=-1)).sum())
    print(f"    分布熵 = {ent:.3f}（在 {math.exp(ent):.2f} 个字之间犹豫）")
    return logits


@torch.no_grad()
def greedy_continue(model, seed, stoi, itos, n_new):
    ids = list(seed)
    out = []
    for step in range(1, n_new + 1):
        ctx_ids = ids[-CTX:]
        logits = model(torch.tensor([ctx_ids]))[0]
        nxt = int(torch.argmax(logits))
        prob = float(F.softmax(logits, dim=-1)[nxt])
        out.append(itos[nxt])
        print(f"\n  第 {step} 步 | 已生成：{''.join(out)}")
        print(f"    选中「{itos[nxt]}」  logit={float(logits[nxt]):.3f}  概率={prob:.3f}")
        show_distribution(model, ctx_ids, itos, len(stoi))
        ids.append(nxt)
    return "".join(out)


def verify_hand_calc():
    """复核笔记里那张手算表：前 5 个分数 + 长尾 4.208。

    注意：这里的 tail 是「未平移」的 e^z 之和，所以 e 也不能平移，
    否则量纲不一致（会算出 0.18 而不是 0.504）。
    """
    logits = np.array([1.884, -0.008, -0.701, -0.842, -1.042])
    tail = 4.208
    e = np.exp(logits)                       # 分数都很小，不需要防溢出平移
    p5 = e / (e.sum() + tail)
    print("\n=== 手算复核（笔记里的数字）===")
    print("  前五概率:", [round(float(x), 3) for x in p5],
          " 长尾:", round(1 - float(p5.sum()), 3))
    print("  交叉熵 -ln p(疑):", round(float(-np.log(p5[0])), 3),
          " 困惑度:", round(float(np.exp(-np.log(p5[0]))), 2))


def main():
    torch.manual_seed(SEED)
    text = build_corpus()
    ids, stoi, itos = encode(text)
    V = len(stoi)
    print(f"语料 {len(text)} 字符，词表 {V} 个")

    X, Y = make_dataset(ids)
    model = TinyLM(V)
    print(f"参数量 {sum(p.numel() for p in model.parameters()):,}")
    print("\n=== 训练 ===")
    train(model, X, Y)
    model.eval()

    # 左侧补齐到窗口长度（用换行，模拟"诗与诗之间"的上下文）
    seed = [stoi["\n"]] * (CTX - len(PROMPT)) + [stoi[c] for c in PROMPT]
    print(f"\n=== 输入「{PROMPT}」，看第一个字怎么被选出来 ===")
    print("  当前窗口最后 16 个字符：", repr("".join(itos[i] for i in seed)))
    show_distribution(model, seed, itos, V)

    print(f"\n=== 贪心解码 {N_NEW} 步 ===")
    out = greedy_continue(model, seed, stoi, itos, N_NEW)
    print(f"\n=== 最终输出：{PROMPT}{out} ===")
    verify_hand_calc()


if __name__ == "__main__":
    main()
