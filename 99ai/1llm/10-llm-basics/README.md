# 10-llm-basics｜语言模型的地基：文字怎么变成模型能吃的东西

## 这一层补的是哪个缺口

`../00-foundations` 讲完了“给定一串数字之后怎么算”：内积、余弦、softmax、梯度、反向传播。但它开头就留了一句“这些数字是模型自己学出来的”，然后就没管了。

这一层把那个缺口补上，回答三个问题，再把它们拼起来跑一遍：

1. **文字怎么变成 token**（编号系统）—— `01-分词.md`
2. **token 怎么变成向量**（embedding）—— `02-向量从哪来.md`
3. **模型到底在优化什么目标**——为什么“猜下一个词”这么蠢的任务，能长出翻译、写代码、推理 —— `03-预测下一个词.md`

第四篇 `04-动手：从n-gram到神经语言模型.md` 把前三篇拼成一次真能跑通的训练。

还有一件事不在这一层：**向量怎么知道谁在前谁在后**（位置编码）。它是专门给注意力打的补丁——注意力一次看全、不数第几个，所以必须额外告诉它顺序。注意力在阶段 3，位置编码就紧跟在其后：`../20-transformer/02-位置编码.md`。

## 和 00 一样的一套骨架

四篇都按同一个节奏写，顺序不要跳：

| 块 | 作用 |
|---|---|
| 这一篇的本质 + 一句话结论 | 先给结论，后面全是论证 |
| 一个生活场景 | 零术语，把问题先摆出来 |
| 这一篇要走的四步 | 先看路线，再进细节 |
| 主体各节 | 每节：这件事要拿什么 → 图 → 读图一句 → 真实数字 |
| 边界与常见误解 | 这套设计什么时候失效 |
| 自测 | 答不上来就回头补 |
| 下一篇 | 一句话勾住下一个问题 |

## 全景：一句话从输入到输出的完整路径

后面所有章节都在细化这张图里的某一段，先记住它：

```
"床前明月光" 
   │  ① 分词
   ▼
["床","前","明","月","光"]           ← token（字符串片段）
   │  ② 查词表
   ▼
[7821, 3321, 5102, 6634, 2015]       ← token ID（整数）
   │  ③ 查 embedding 矩阵
   ▼
5 × 768 的矩阵                        ← 向量（这一层从“数字”变成“有语义的数字”）
   │  ④ 加位置信息（阶段 3，紧跟注意力）
   ▼
5 × 768（每个向量已带上“我是第几个”）
   │  ⑤ Transformer 若干层（阶段 3）
   ▼
5 × 768（每个位置都融合了上下文）
   │  ⑥ 输出层：和词表每个词算内积
   ▼
5 × 50257 的分数（logits）
   │  ⑦ softmax（阶段 0 已讲）
   ▼
每个位置的下一个词概率分布
   │  ⑧ 采样 / 取最大
   ▼
"疑"
```

**看懂这张图，你就知道一个 LLM 在做什么了。** 剩下的全是“每一段怎么做得更好”。

## 篇目

| 文件 | 回答什么问题 | 主图 | 读完你应该能 |
|---|---|---|---|
| `01-分词.md` | 文字怎么切成 token，词表怎么定 | `tokenizer-bpe`、`tokenizer-zh-cost`、`tokenizer-zh-cover`、`pinyin-syllable` | 手推 BPE 的十步合并；解释模型为什么数不清 strawberry 里有几个 r；用覆盖率与压缩率解释各语言词表为什么落在同一量级 |
| `02-向量从哪来.md` | token ID 怎么变成有语义的向量 | `embedding-lookup`、`embedding-kingqueen`、`embedding-dim` | 说清矩阵形状与参数量；解释 768 这一维是谁定的；解释“国王 − 男人 + 女人”为什么落在王后附近；说清稀疏更新为什么让冷门词学不好 |
| `03-预测下一个词.md` | 为什么“猜下一个词”这么蠢的任务能带来智能 | `lm-device`、`lm-two-probs`、`lm-machine`、`lm-shift`、`lm-sampling` | 说清“语言模型是 token 概率机”的输入输出；分开讲“模型直接给的一排概率”和“乘出来的整句概率”；写出自回归分解式；说清错位一位怎么把一个窗口变成上万个样本；说清一次 step 动什么、为什么按验证损失停；把采样参数调成想要的效果 |
| `04-动手：从n-gram到神经语言模型.md` | 亲手跑一个最小的语言模型 | `char-lm-overfit`、`char-lm-data` | 实测 n-gram 与神经 LM 的困惑度差距；判断什么时候必须早停 |

图都在 `../assets/`，正文引用 `.svg`，同名 `.png` 供直接查看。

## 和前后章节的边界

| 内容 | 在哪讲 | 为什么不在这里 |
|---|---|---|
| softmax、交叉熵、困惑度的原理 | `../00-foundations/03`、`../00-foundations/04` | 已讲透，这里只讲“在语言模型里怎么读这些数” |
| 梯度、反向传播、网络怎么叠 | `../00-foundations/05`–`07` | 这里只负责把零件拼起来跑一次 |
| 注意力机制本身 | `../20-transformer/01-注意力.md` | 属于下一层，这里只需要知道“它要吃 n × d 的矩阵” |
| 位置编码 | `../20-transformer/02-位置编码.md` | 它补的是“注意力不数第几个”，没有注意力就没有这个缺口 |
| 静态词向量 vs 上下文向量 | 本层 `02` 提一句，深入在 `../20-transformer` | 它本质是注意力带来的效果 |
| 因果掩码 | `../20-transformer/04-掩码.md`（待写） | 本层 `03` 只交代为什么不能偷看后面 |
| 预训练的数据工程、Scaling Law | `../30-training` | 那是“怎么把这件事做到千亿规模”，本层只讲“为什么这个目标成立” |
| 曝光偏差怎么缓解 | 本层 `04` 只点出机制 | 缓解手段属于阶段 4 |

## 完成标准

- [ ] 能画出上面那张全景图，并说出每一步的张量形状
- [ ] 给定 10 个词的小语料，能手算 BPE 的前两步合并
- [ ] 能算出“词表 5 万、维度 768”的 embedding 层有多少参数，占 GPT-2 的多少比例
- [ ] 能说清“输入和标签只差一位”为什么让一个 2048 的窗口产出 2047 个训练样本
- [ ] 能写出一段 20 行的代码，从 token 序列算出下一个词的概率分布
- [ ] 能说清“预测下一个词”这个目标的两个长处和三个根本局限

## 配套代码

| 脚本 | 用途 |
|---|---|
| `91-code/bpe_demo.py` | BPE 十步合并逐步打印，`01` 篇的表格就是它的真实输出 |
| `91-code/char_lm_demo.py` | 字符级语言模型：n-gram vs 神经 LM，含困惑度与采样对比（跑完约 9 秒） |
| `91-code/make_tokenizer_figure.py` | 出 `assets/tokenizer-bpe` |
| `91-code/make_tokenizer_zh_figure.py` | 出 `assets/tokenizer-zh-cost`（tiktoken 三套词表的真实读数） |
| `91-code/make_tokenizer_zh_cover_figure.py` | 出 `assets/tokenizer-zh-cover`（六个词表的汉字占比与压缩率） |
| `91-code/make_pinyin_syllable_figure.py` | 出 `assets/pinyin-syllable`（400 个读音格 vs 6763 个字的实算） |
| `91-code/make_embedding_figures.py` | 出 `assets/embedding-lookup`、`assets/embedding-kingqueen` |
| `91-code/make_embedding_dim_figure.py` | 出 `assets/embedding-dim`（维度 d 从哪来：头数 × 每头宽度、d ∝ 参数^(1/3)） |
| `91-code/make_lm_objective_figures.py` | 出 `assets/lm-machine`（概率机：n 排输出 + 50257 维摊开）、`assets/lm-shift`、`assets/lm-sampling` |
| `91-code/make_two_probs_figure.py` | 出 `assets/lm-two-probs`（上半模型给的、下半乘出来的），`03` 篇区分两样概率的图 |
| `91-code/make_lm_device_figure.py` | 出 `assets/lm-device`（上图：进料 n 个 token、机器、出料一排概率、两个“不负责”） |
| `91-code/make_char_lm_figures.py` | 出 `assets/char-lm-overfit`、`assets/char-lm-data` |

位置编码的三份脚本（`position_demo.py`、`make_position_figures.py`、`make_position_schemes_figure.py`）也在 `91-code/` 里，但它们服务的是阶段 3 的 `../20-transformer/02-位置编码.md`。

出图脚本一般同时写 PNG 和 SVG（`switch_figure_format.py` 可批量切换格式）；正文里的数都来自上面两个 demo 脚本的真实输出。

实测结果（1.2 万字符语料，921 字词表）：

| 模型 | 参数量 | 验证 PPL |
|---|---|---|
| unigram（加一平滑） | — | 163.97 |
| bigram（加一平滑） | 84 万格子 | 116.33 |
| 神经 LM ctx=16 emb=64 hid=256 | 558,041 | 31.38（第 3 轮，之后过拟合到 59.06） |
| 神经 LM ctx=8 emb=32 hid=64 | 105,785 | 30.24（第 8 轮） |

两个可以直接拿去用的结论：**参数多 5 倍没换来更好效果（数据不够），以及贪心解码会逐字复现训练集原句。**
