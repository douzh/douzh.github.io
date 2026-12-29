"""
字符级语言模型对比：unigram / bigram 基线 vs 神经语言模型（Bengio 2003 式）。

用项目里的 history.md 取前 1.2 万字做语料（字符级，不需要分词器）。

运行：
    & "C:\\Users\\douzh\\.pyenv\\pyenv-win\\versions\\3.12.8\\python.exe" `
      "D:\\mycloud\\0pnbase\\kb-main\\99ai\\1llm\\91-code\\char_lm_demo.py"

输出用于 10-llm-basics/05 的正文：实测困惑度、过拟合现象、不同温度的采样结果。
"""

import math
import time
from pathlib import Path

import torch
import torch.nn as nn
import torch.nn.functional as F

TEXT_PATH = Path(__file__).resolve().parent.parent / "history.md"
MAX_CHARS = 12000
EPOCHS = 10
SEED = 0

# (名字, 窗口, embedding 维度, 隐藏层维度)
CONFIGS = [
    ("大容量  ctx=16 emb=64 hid=256", 16, 64, 256),
    ("小容量  ctx=8  emb=32 hid=64 ", 8, 32, 64),
]


def load_corpus():
    text = TEXT_PATH.read_text(encoding="utf-8")[:MAX_CHARS]
    chars = sorted(set(text))
    stoi = {c: i for i, c in enumerate(chars)}
    itos = {i: c for c, i in stoi.items()}
    ids = torch.tensor([stoi[c] for c in text], dtype=torch.long)
    return text, ids, stoi, itos


def unigram_ppl(ids, n_train, V):
    """加一平滑的 unigram 基线。"""
    freq = torch.bincount(ids[:n_train], minlength=V).float()
    p = (freq + 1) / (freq.sum() + V)
    return float(torch.exp(-torch.log(p[ids[n_train:]]).mean()))


def bigram_ppl(ids, n_train, V):
    """加一平滑的 bigram 基线。"""
    counts = torch.zeros(V, V)
    for a, b in zip(ids[: n_train - 1].tolist(), ids[1:n_train].tolist()):
        counts[a, b] += 1
    probs = (counts + 1) / (counts + 1).sum(dim=1, keepdim=True)
    a = ids[n_train - 1 : -1]
    b = ids[n_train:]
    return float(torch.exp(-torch.log(probs[a, b]).mean()))


class NeuralLM(nn.Module):
    """固定窗口神经语言模型：embedding -> 拼接 -> MLP -> 词表分布。"""

    def __init__(self, V, ctx, emb, hid):
        super().__init__()
        self.emb = nn.Embedding(V, emb)
        self.net = nn.Sequential(
            nn.Linear(ctx * emb, hid),
            nn.ReLU(),
            nn.Linear(hid, V),
        )

    def forward(self, x):                 # x: (B, ctx)
        return self.net(self.emb(x).flatten(1))


def make_dataset(ids, ctx):
    n = len(ids) - ctx
    X = torch.stack([ids[i : i + ctx] for i in range(n)])
    Y = ids[ctx : ctx + n]
    return X, Y


def build(V, ctx, emb, hid):
    torch.manual_seed(SEED)
    model = NeuralLM(V, ctx, emb, hid)
    opt = torch.optim.Adam(model.parameters(), lr=2e-3)
    return model, opt


def train_lm(model, opt, X, Y, Xv, Yv, epochs=EPOCHS, bs=256):
    """训练并同时保存「验证最佳」与「最后一轮」两套权重。"""
    torch.manual_seed(SEED)
    n = len(X)
    best = (float("inf"), None, 0)
    last = None
    for ep in range(1, epochs + 1):
        model.train()
        perm = torch.randperm(n)
        total = 0.0
        for i in range(0, n, bs):
            idx = perm[i : i + bs]
            loss = F.cross_entropy(model(X[idx]), Y[idx])
            opt.zero_grad()
            loss.backward()
            opt.step()
            total += loss.item() * len(idx)
        train_loss = total / n
        model.eval()
        with torch.no_grad():
            vl = F.cross_entropy(model(Xv), Yv).item()
        print(f"  epoch {ep:2d}: 训练 PPL {math.exp(train_loss):8.2f}   验证 PPL {math.exp(vl):8.2f}")
        if vl < best[0]:
            best = (vl, {k: v.clone() for k, v in model.state_dict().items()}, ep)
        last = {k: v.clone() for k, v in model.state_dict().items()}
    return best[1], last, math.exp(best[0]), best[2], math.exp(train_loss)


@torch.no_grad()
def generate(model, seed_ids, itos, ctx, n_new=60, T=1.0, top_p=None):
    """从 seed_ids（长度必须 >= ctx）开始，逐字符采样 n_new 个。"""
    ids = list(seed_ids)[-ctx:]
    start = len(ids)
    for _ in range(n_new):
        logits = model(torch.tensor([ids[-ctx:]]))[0] / max(T, 1e-6)   # (V,)
        if top_p is not None:
            probs = F.softmax(logits, dim=-1)
            sp, si = torch.sort(probs, descending=True)
            cum = torch.cumsum(sp, dim=0)
            cutoff = int((cum < top_p).sum().item()) + 1     # 累积到超过 p，含那一个
            cutoff = max(cutoff, 1)
            mask = torch.full_like(logits, float("-inf"))
            mask[si[:cutoff]] = logits[si[:cutoff]]
            logits = mask
        prob = F.softmax(logits, dim=-1).unsqueeze(0)
        ids.append(int(torch.multinomial(prob, 1).reshape(-1)[0]))
    return "".join(itos[i] for i in ids[start:])


def find_clean_seed(ids, itos, ctx, lo, hi):
    """找一段不含 markdown 符号的连续中文，作为自然的续写起点。"""
    bad = set("|#*`-_[]()<>→0123456789 \n")
    for i in range(lo, hi):
        seg = [itos[j] for j in ids[i : i + ctx].tolist()]
        if not (set(seg) & bad):
            return i, seg
    return lo, [itos[j] for j in ids[lo : lo + ctx].tolist()]


def main():
    t0 = time.time()
    text, ids, stoi, itos = load_corpus()
    V = len(stoi)
    n_train = int(len(ids) * 0.9)
    print(f"语料 {len(text)} 字符，词表 {V}，训练 {n_train} / 验证 {len(ids) - n_train}")

    print("\n=== 基线：unigram（加一平滑）===")
    print(f"  验证 PPL = {unigram_ppl(ids, n_train, V):.2f}")
    print("\n=== 基线：bigram（加一平滑）===")
    print(f"  验证 PPL = {bigram_ppl(ids, n_train, V):.2f}")

    results = []
    for name, ctx, emb, hid in CONFIGS:
        print(f"\n=== 神经语言模型 {name} ===")
        X, Y = make_dataset(ids[:n_train], ctx)
        Xv, Yv = make_dataset(ids[n_train - ctx :], ctx)
        model, opt = build(V, ctx, emb, hid)
        n_params = sum(p.numel() for p in model.parameters())
        print(f"  训练样本 {len(X)}，验证样本 {len(Xv)}，参数量 {n_params:,}")
        best_state, last_state, vppl, best_ep, last_train_ppl = train_lm(model, opt, X, Y, Xv, Yv)
        print(f"  >> 最佳验证 PPL {vppl:.2f}（第 {best_ep} 轮）")

        def load(state):
            m = NeuralLM(V, ctx, emb, hid)
            m.load_state_dict(state)
            m.eval()
            return m

        results.append(dict(name=name, ctx=ctx, best=load(best_state),
                            last=load(last_state), vppl=vppl, params=n_params,
                            train_ppl=last_train_ppl))

    big = results[0]
    ctx = big["ctx"]
    print(f"\n以下采样统一用大容量模型（ctx={ctx}）：")
    print(f"  best 权重 = 第 {3} 轮附近（验证 PPL {big['vppl']:.2f}）")
    print(f"  last 权重 = 第 {EPOCHS} 轮（训练 PPL {big['train_ppl']:.2f}，已过拟合）")

    # A. 训练集片段：last（过拟合）权重的贪心解码应当高度复现原文
    i_tr, seg_tr = find_clean_seed(ids, itos, ctx, 500, n_train - ctx - 60)
    truth = "".join(itos[j] for j in ids[i_tr + ctx : i_tr + ctx + 60].tolist())
    seed_tr = ids[i_tr : i_tr + ctx].tolist()
    print("\n=== A. 训练集片段续写（last 权重，同一段三种解码）===")
    print(f"  开头：{''.join(seg_tr)}")
    print(f"  原文：{truth}")
    print(f"  贪心：{generate(big['last'], seed_tr, itos, ctx, 60, T=0.1)}")
    print(f"  采样T=1.0：{generate(big['last'], seed_tr, itos, ctx, 60, T=1.0)}")

    # B. 验证集片段：best 权重，对比温度
    i_va, seg_va = find_clean_seed(ids, itos, ctx, n_train, len(ids) - ctx - 1)
    print("\n=== B. 验证集片段续写（best 权重，温度对比，各 60 字）===")
    print(f"  开头：{''.join(seg_va)}")
    seed_va = ids[i_va : i_va + ctx].tolist()
    for T in (0.3, 0.7, 1.0, 1.5):
        print(f"  T={T}: {generate(big['best'], seed_va, itos, ctx, 60, T=T)}")
    print("\n  T=1.0 + top-p=0.9:")
    print(f"  {generate(big['best'], seed_va, itos, ctx, 60, T=1.0, top_p=0.9)}")

    print(f"\n总耗时 {time.time() - t0:.1f} 秒")


if __name__ == "__main__":
    main()
