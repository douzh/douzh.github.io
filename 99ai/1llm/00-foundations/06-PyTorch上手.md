# PyTorch 最小上手：把前面四篇写成代码

**一句话结论**：PyTorch 帮你做两件手算很烦的事——自动求梯度、批量做大矩阵乘法。训练永远是同一个五步循环，没有例外。

**前置知识**：01-05 全部
**对应阶段**：阶段 1（动手实验）

---

## 环境（本机已实测可用）

| 项 | 值 |
|---|---|
| 解释器 | `C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe` |
| Python | 3.12.8 |
| numpy | 2.2.6 |
| torch | 2.11.0+cpu |
| mpmath | 1.3.0 |

**两个坑，都踩过了，写在这里省你时间：**

1. 终端里直接敲 `python` 会命中另一个运行时（沙箱自带的 3.13，没有 numpy/torch），报 `ModuleNotFoundError`。跑代码必须用上面的完整路径。
2. `torch.optim` 内部会 import `sympy`，而 `sympy` 依赖 `mpmath`。本机原本缺这个包，报错长得像这样：

```
ImportError: SymPy now depends on mpmath as an external library.
```

修法：`python -m pip install "mpmath<1.4"`。注意**必须限定 `<1.4`**——直接装最新版会装上 1.4.1，而 sympy 1.14 要求 `<1.4`，版本冲突，问题依旧。

## 张量与 autograd

张量 = 带"求导记录"的多维数组。跟 numpy 数组几乎一样，多了一个能力：**它记得自己是怎么被算出来的**。

```python
import torch

w = torch.tensor(4.0, requires_grad=True)   # 要求 PyTorch 盯着这个数

f = w ** 2          # 前向
f.backward()        # 反向：自动算 df/dw
print(w.grad)       # tensor(8.)  —— 正是 2w = 8
```

`requires_grad=True` 的意思是"把它参与的所有运算都记进计算图"。`backward()` 沿图往回走，用链式法则算出梯度，存进 `.grad`。

03 篇那只手下山的手，这里一行搞定。

## 五步训练循环

```python
pred = model(x)          # 1 前向：算预测
loss = loss_fn(pred, y)  # 2 算损失
optimizer.zero_grad()    # 3 清空上一步的梯度
loss.backward()          # 4 反向：算每个参数的梯度
optimizer.step()         # 5 按梯度更新参数
```

**第 3 步为什么必须清空？** 因为 PyTorch 的梯度是**累加**的：`backward()` 把梯度加到 `.grad` 上，而不是覆盖。忘了清零，梯度会一轮轮叠加，有效步长越来越大，训练失控。这是新手第一号 bug，下面有实测。

## 实验一：手写梯度下降（对照 03 篇）

不用 optimizer，手动更新，看清每一步：

```python
import torch

w = torch.tensor(4.0, requires_grad=True)
for step in range(5):
    loss = w ** 2
    loss.backward()
    print(f"step {step}: w={w.item():.4f} grad={w.grad.item():.4f} loss={loss.item():.4f}")
    with torch.no_grad():        # 更新参数时不要记录梯度
        w -= 0.1 * w.grad
    w.grad.zero_()
```

实测输出：

```
step 0: w=4.0000 grad=8.0000 loss=16.0000
step 1: w=3.2000 grad=6.4000 loss=10.2400
step 2: w=2.5600 grad=5.1200 loss=6.5536
step 3: w=2.0480 grad=4.0960 loss=4.1943
step 4: w=1.6384 grad=3.2768 loss=2.6844
```

和 03 篇那张手算表一模一样。`torch.no_grad()` 的作用：更新参数这个动作本身不该被记进计算图，否则图会越拉越长。

## 实验二：一个小网络（对照 04 篇）

任务：平面上的两团点，判断属于哪一类。

```python
import torch, torch.nn as nn

torch.manual_seed(0)
n = 400
x0 = torch.randn(n//2, 2) * 0.5 + torch.tensor([-1.0, -1.0])
x1 = torch.randn(n//2, 2) * 0.5 + torch.tensor([ 1.0,  1.0])
X = torch.cat([x0, x1])
y = torch.cat([torch.zeros(n//2), torch.ones(n//2)]).reshape(-1, 1)

model = nn.Sequential(
    nn.Linear(2, 8),
    nn.ReLU(),        # 非线性
    nn.Linear(8, 1),
    nn.Sigmoid(),     # 输出压到 0~1，当概率
)
loss_fn = nn.BCELoss()                                  # 二分类交叉熵
opt = torch.optim.SGD(model.parameters(), lr=0.1)

for epoch in range(300):
    pred = model(X)
    loss = loss_fn(pred, y)
    opt.zero_grad()
    loss.backward()
    opt.step()
    if epoch % 50 == 0:
        acc = ((pred > 0.5).float() == y).float().mean().item()
        print(f"epoch {epoch:3d} loss={loss.item():.4f} acc={acc:.3f}")
```

实测：

```
epoch   0 loss=0.7568 acc=0.500
epoch  50 loss=0.1273 acc=0.990
epoch 100 loss=0.0573 acc=0.990
epoch 150 loss=0.0417 acc=0.990
epoch 200 loss=0.0349 acc=0.990
epoch 250 loss=0.0310 acc=0.990
最终：loss=0.0282 acc=0.990
```

acc 停在 0.99 而不是 1.00，因为两团点有重叠，交界处那几条样本本来就分不清——这是数据的锅，不是模型的锅。

对照关系：

| 04 篇的手工版 | 这里的框架版 |
|---|---|
| 手写 $z = wx + b$ | `nn.Linear(2, 8)`（自动管理几百个权重） |
| 手算链式法则 | `loss.backward()` |
| 手写 $w \mathrel{-}= \eta \cdot \text{grad}$ | `opt.step()` |

## 实验三：验证 autograd 与手推一致

这一步最值钱：用 04 篇那个例子，看框架算的梯度和手算是否一致。

```python
x = torch.tensor(1.0)
w  = torch.tensor(2.0, requires_grad=True)
w2 = torch.tensor(3.0, requires_grad=True)
target = torch.tensor(10.0)

z = w * x
a = torch.relu(z)
y = w2 * a
loss = 0.5 * (y - target) ** 2
loss.backward()

print(loss.item(), w2.grad.item(), w.grad.item())
```

实测：

```
前向：z=2.00  a=2.00  y=6.00  L=8.00
反向：dL/dw2=-8.00  dL/dw=-12.00
更新后：w=3.20 w2=3.80 y=12.16 L=2.33
```

和 04 篇手算的 -8、-12 完全对上，损失从 8 降到 2.33 也对上。**从此你可以完全信任 `backward()`，把脑力留给结构设计。**

## 四个实测出来的反直觉现象

这些是我真跑出来的，跟你"书上应该怎样"的预期可能不一样，值得单独看。

**1. 删掉 ReLU，这个任务照样 0.99**

实测：无激活 loss=0.0240 acc=0.990，甚至比有 ReLU 的 0.0282 还低。

原因：这两团点在对角线上，**本身就是线性可分的**，一条直线就能切开。所以线性模型够用，而且参数更少、更不容易过拟合。

真正的差别要在非线性数据上看。同心圆数据（内圈一类、外圈一类）实测：

| 模型 | loss | acc |
|---|---|---|
| 无激活（纯线性） | 0.6721 | 0.600 |
| 有 ReLU | 0.0502 | 0.985 |

纯线性只能画一条直线，切不开同心圆；有非线性才能弯着切。**所以"必须非线性"这个结论是对的，只是要拿对的数据去验证它。**

**2. 学习率 5.0 不但没炸，还比 0.1 收敛得快**

实测四个学习率：

| lr | loss | acc |
|---|---|---|
| 0.1 | 0.0282 | 0.990 |
| 5.0 | 0.0035 | 1.000 |
| 50.0 | 0.0000 | 1.000 |
| 200.0 | 1.7500 | 0.983 |

lr=50 甚至完美收敛，200 才开始明显变差。

原因是 sigmoid + 二分类交叉熵的梯度本身很小（sigmoid 在两端饱和，梯度趋近 0），任务又简单，容得下很大的步子。**"学习率太大就爆"是有前提的**：网络更深、激活更敏感、数据更复杂时，同样的 5.0 早就发散成 NaN 了。

记住这个感觉：超参数没有绝对的安全值，只有相对于当前任务的安全值。

**3. 忘记 `zero_grad()` 不会立刻报错，而是悄悄跑偏**

实测 120 轮：

```
epoch   0 loss=0.7568
epoch  20 loss=0.0458
epoch  40 loss=0.0566
epoch  60 loss=0.0630
epoch  80 loss=0.0623
epoch 100 loss=0.0468
```

loss 先降到 0.046，然后开始反弹、抖动，再也回不到下降状态。它不会给你任何报错——这类"不报错但结果不对"的 bug 最耗时间，所以五步循环的第 3 步一定要条件反射地写上。

**4. 参数量比你想的少**

这个网络总共 2×8 + 8 + 8×1 + 1 = **33 个参数**，就完成了分类。对比一下：GPT-3 是 1750 亿个参数。同一个 `nn.Linear`，只是宽得多、多得多。

## 常用的几个开关

| 代码 | 作用 | 什么时候用 |
|---|---|---|
| `model.train()` | 开启 dropout / BN 的训练行为 | 训练前 |
| `model.eval()` | 关闭上述行为 | 评估前 |
| `with torch.no_grad():` | 不记录计算图 | 推理、手动更新参数 |
| `opt.zero_grad()` | 清零梯度 | 每一步 |
| `x.to('cuda')` | 移到 GPU | 有卡时 |

忘了 `model.eval()`，dropout 会在评估时继续随机丢弃神经元，指标忽高忽低——第二号常见 bug。

## 配套脚本怎么跑

我把上面所有实验合成一个脚本：`91-code\foundations_demo.py`。

```powershell
$py = "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe"
& $py "D:\mycloud\0pnbase\kb-main\99ai\1llm\91-code\foundations_demo.py"
```

想省事可以在当前会话里设个别名：

```powershell
Set-Alias py312 "C:\Users\douzh\.pyenv\pyenv-win\versions\3.12.8\python.exe"
```

## 边界与常见误解

- **`nn.Linear` 的权重形状是 `(out, in)`**，算的是 `x @ W.T + b`，和数学书写法转置了一下。维度对不上时先查这里。
- **CPU 版够用**。这里所有原理在 GPU 上一模一样，只是快慢差别。先用小例子跑通再谈算力。
- **`loss.item()` 会触发同步**，训练循环里频繁调用会拖慢速度（GPU 上尤其明显）。打印用没问题，别在关键路径上用。
- **`torch.manual_seed()` 只保证同一台机器同一版本可复现**。换版本、换硬件，结果可能有微小差异。

## 自测

1. 把实验二的 `nn.ReLU()` 删掉，先预测结果，再跑一遍。为什么这个任务上看不出差别？换成什么数据能看出差别？
2. 把 `opt.zero_grad()` 注释掉，跑 120 轮，描述 loss 的变化轨迹。
3. 实验三里 `x` 没有 `requires_grad=True`，为什么还能算出 `w` 的梯度？
4. 把实验二的学习率改成 200.0，观察结果并解释。
5. 把这个网络改成三层（2 → 8 → 8 → 1），参数量变成多少？预测效果会更好还是更差。
