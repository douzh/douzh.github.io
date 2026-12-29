"""
BPE 合并过程演示：用 Sennrich 2016 论文里的经典小语料，把每一步合成都打出来。

运行：
    $py = "C:\\Users\\douzh\\.pyenv\\pyenv-win\\versions\\3.12.8\\python.exe"
    & $py "D:\\mycloud\\0pnbase\\kb-main\\99ai\\1llm\\91-code\\bpe_demo.py"

输出用于 10-llm-basics/01-分词 的正文，保证笔记里的合并序列是真的。
"""

from collections import Counter


CORPUS = {
    "low": 5,
    "lower": 2,
    "newest": 6,
    "widest": 3,
}

EOW = "</w>"          # 词尾标记：让模型知道 "low" 和 "lower" 的 o-w 不是一回事


def to_symbols(word):
    """一个词拆成字符序列，末尾加词尾标记。"""
    return tuple(word) + (EOW,)


def merge_pair(word_counts, pair, new_symbol):
    """把 word_counts 里所有的 pair 合并成 new_symbol。"""
    merged = Counter()
    for symbols, freq in word_counts.items():
        out = []
        i = 0
        while i < len(symbols):
            if i < len(symbols) - 1 and (symbols[i], symbols[i + 1]) == pair:
                out.append(new_symbol)
                i += 2
            else:
                out.append(symbols[i])
                i += 1
        merged[tuple(out)] += freq
    return merged


def show(word_counts, title):
    print(f"\n{title}")
    for symbols, freq in sorted(word_counts.items(), key=lambda kv: -kv[1]):
        print(f"  {' '.join(symbols):28s}  ×{freq}")


def main():
    word_counts = Counter({to_symbols(w): f for w, f in CORPUS.items()})
    show(word_counts, "初始状态（每个字符是一个 token）")

    vocab = set()
    for symbols in word_counts:
        vocab.update(symbols)
    print(f"\n初始词表大小：{len(vocab)}  ->  {' '.join(sorted(vocab))}")

    for step in range(1, 11):
        pairs = Counter()
        for symbols, freq in word_counts.items():
            for a, b in zip(symbols, symbols[1:]):
                pairs[(a, b)] += freq

        if not pairs:
            break

        top_n = pairs.most_common(3)
        best_pair, best_count = top_n[0]
        # 同频时按字母序取第一个，保证结果可复现
        tied = sorted([p for p in pairs.items() if p[1] == best_count])
        best_pair = tied[0][0]

        new_symbol = best_pair[0] + best_pair[1]
        word_counts = merge_pair(word_counts, best_pair, new_symbol)

        # 词表 = 当前所有词里实际出现的 token 集合
        vocab = set()
        for symbols in word_counts:
            vocab.update(symbols)

        tie_note = f"（并列 {len(tied)} 个，取字母序第一）" if len(tied) > 1 else ""
        print(f"\n第 {step} 步：合并 ('{best_pair[0]}','{best_pair[1]}') 频次 {best_count}{tie_note}")
        print(f"        候选前三：{top_n}")
        print(f"        -> 新 token '{new_symbol}'，当前词表 {len(vocab)} 个")

    show(word_counts, "10 步之后")

    print("\n注意：'low' 和 'lower' 的 o-w 已经被合并成 'ow'，但 'low' 结尾带 </w>，")
    print("     所以 'low' 不会因为 'lower' 的存在而丢掉自己的词尾信号。")


if __name__ == "__main__":
    main()
