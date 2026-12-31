# -*- coding: utf-8 -*-
r"""GPT-2 small 参数账：逐项拆到矩阵一级，对到官方公布的 124,439,808

跑法：
& "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe" params_demo.py
"""
import sys

sys.stdout.reconfigure(encoding="utf-8")

D, N_LAYER, N_HEAD, VOCAB, CTX, D_FF = 768, 12, 12, 50257, 1024, 3072
OFFICIAL = 124_439_808  # 官方 GPT-2 small 参数量


def main():
    wte = VOCAB * D
    wpe = CTX * D

    a_qkv_w = 3 * D * D
    a_qkv_b = 3 * D
    a_proj_w = D * D
    a_proj_b = D
    attn = a_qkv_w + a_qkv_b + a_proj_w + a_proj_b

    ln = 2 * 2 * D  # 一层里两个 LayerNorm，每个 γ+β 各 D 个

    f_fc_w = D * D_FF
    f_fc_b = D_FF
    f_proj_w = D_FF * D
    f_proj_b = D
    ffn = f_fc_w + f_fc_b + f_proj_w + f_proj_b

    per_layer = attn + ln + ffn
    layers12 = per_layer * N_LAYER
    final_ln = 2 * D
    total = wte + wpe + layers12 + final_ln

    print("=" * 68)
    print("GPT-2 small：d=768，12 层，12 头，词表 50257，上下文 1024，FFN 中间宽 3072")
    print("=" * 68)
    print(f"  词表 embedding   {VOCAB} × {D}            = {wte:>12,}")
    print(f"  位置 embedding   {CTX} × {D}             = {wpe:>12,}")
    print(f"  每层 注意力 QKV   3 × {D} × {D}         = {a_qkv_w:>12,}")
    print(f"       偏置         3 × {D}               = {a_qkv_b:>12,}")
    print(f"       输出投影      {D} × {D}             = {a_proj_w:>12,}")
    print(f"       偏置         {D}                   = {a_proj_b:>12,}")
    print(f"       小计                               = {attn:>12,}")
    print(f"       LayerNorm ×2  2 × 2 × {D}         = {ln:>12,}")
    print(f"       FFN 放大      {D} × {D_FF}          = {f_fc_w:>12,}")
    print(f"       偏置         {D_FF}                 = {f_fc_b:>12,}")
    print(f"       FFN 压回      {D_FF} × {D}          = {f_proj_w:>12,}")
    print(f"       偏置         {D}                   = {f_proj_b:>12,}")
    print(f"       小计                               = {ffn:>12,}")
    print(f"       每层合计                            = {per_layer:>12,}")
    print(f"  {N_LAYER} 层                                 = {layers12:>12,}")
    print(f"  最终 LayerNorm   2 × {D}               = {final_ln:>12,}")
    print(f"  {'总计':<36}= {total:>12,}")
    print(f"  官方公布值                              = {OFFICIAL:>12,}")
    print(f"  差                                      = {total - OFFICIAL:>12,}")

    print()
    print("占比：")
    print(f"  词表 embedding  {wte/total*100:6.2f}%")
    print(f"  位置 embedding  {wpe/total*100:6.2f}%")
    print(f"  12 层           {layers12/total*100:6.2f}%"
          f"（注意力 {attn*N_LAYER/total*100:.2f}%"
          f"、FFN {ffn*N_LAYER/total*100:.2f}%"
          f"、LayerNorm {ln*N_LAYER/total*100:.2f}%）")
    print(f"  最终 LayerNorm  {final_ln/total*100:6.3f}%")

    print()
    print("三个容易记错的地方：")
    print(f"  1. 漏掉 LayerNorm 会少 {ln*N_LAYER+final_ln:,} 个参数"
          f"（占 {(ln*N_LAYER+final_ln)/total*100:.2f}%），账就对不上官方值")
    print(f"  2. 注意力里的大头是 QKV 投影（{a_qkv_w:,}），不是输出投影（{a_proj_w:,}）")
    print(f"  3. 每层里 FFN 比注意力贵：{ffn:,} vs {attn:,}，比值 {ffn/attn:.3f}")
    print()
    print("形状账（一次前向，n=4 个 token）：")
    print(f"  token ID            4 个整数")
    print(f"  查表之后            4 × {D}")
    print(f"  加位置之后          4 × {D}")
    print(f"  过 12 层之后        4 × {D}   ← 形状一直没变")
    print(f"  输出层              {D} × {VOCAB} = {D*VOCAB:,}（与词表 embedding 共享，不重复计）")
    print(f"  取最后一个位置       {VOCAB} 个 logits")


if __name__ == "__main__":
    main()
