"""
00-foundations 配套代码：把 01-06 篇的数学例子跑一遍。

运行：
    $py = "C:\\Users\\douzh\\.pyenv\\pyenv-win\\versions\\3.12.8\\python.exe"
    & $py "D:\\mycloud\\0pnbase\\kb-main\\99ai\\1llm\\91-code\\foundations_demo.py"

依赖：numpy、torch（本机已验证 torch 2.11.0+cpu）
"""

import numpy as np
import torch
import torch.nn as nn


def line(title):
    print("\n" + "=" * 60)
    print(title)
    print("=" * 60)


# ---------------------------------------------------------------- 01 内积
def demo_dot_product():
    line("01 内积与余弦相似度：猫 / 狗 / 汽车")
    cat = np.array([8.0, 3.0, 9.0])     # 毛茸茸, 会叫, 可爱
    dog = np.array([7.0, 5.0, 6.0])
    car = np.array([1.0, 8.0, 1.0])

    def cos(a, b):
        return a @ b / (np.linalg.norm(a) * np.linalg.norm(b))

    print(f"猫·狗   = {cat @ dog:.1f}   余弦 = {cos(cat, dog):.3f}")
    print(f"猫·汽车 = {cat @ car:.1f}   余弦 = {cos(cat, car):.3f}")
    print("结论：内积大 -> 特征更一致；余弦把长度因素除掉后结论不变。")

    A = np.array([[1, 2, 3], [4, 5, 6]])
    B = np.array([[1, 0], [0, 1], [2, 2]])
    print(f"\n矩阵乘法 A(2x3) @ B(3x2) =\n{A @ B}")
    print("验证：结果(1,1) = [1,2,3]·[1,0,2] = 7")


# ------------------------------------------------- 02 softmax / 交叉熵
def demo_softmax():
    line("02 softmax、交叉熵、困惑度")

    def softmax(z):
        z = np.asarray(z, dtype=float)
        z = z - z.max()          # 数值稳定
        e = np.exp(z)
        return e / e.sum()

    for z in ([2.0, 1.0, 0.0], [3.0, 1.0, -1.0]):
        p = softmax(z)
        print(f"softmax({z}) = {np.round(p, 4)}  和 = {p.sum():.4f}")

    p = softmax([2.0, 1.0, 0.0])
    ce = -np.log(p[0])
    print(f"\n正确答案是第 1 项(概率 {p[0]:.3f})：")
    print(f"  交叉熵 L   = {ce:.4f}")
    print(f"  困惑度 e^L = {np.exp(ce):.4f}  -> 约等于在 1.5 个词里犹豫")

    # 数值稳定的必要性
    big = np.array([1000.0, 999.0, 998.0])
    with np.errstate(over="ignore"):
        naive = np.exp(big) / np.exp(big).sum()
    print(f"\n不减去最大值时 softmax([1000,999,998]) = {naive}  (nan)")
    print(f"减去最大值后 = {softmax(big)}  结果正确")

    # 温度
    z = np.array([2.0, 1.0, 0.0])
    for T in (0.5, 1.0, 2.0):
        print(f"  T={T}: {np.round(softmax(z / T), 4)}")


# --------------------------------------------------- 03 梯度下降
def demo_gradient_descent():
    line("03 梯度下降：f(w)=w^2，从 w=4 出发，lr=0.1")
    w = torch.tensor(4.0, requires_grad=True)
    for step in range(5):
        loss = w ** 2
        loss.backward()
        print(f"step {step}: w={w.item():.4f}  grad={w.grad.item():.4f}  loss={loss.item():.4f}")
        with torch.no_grad():
            w -= 0.1 * w.grad
        w.grad.zero_()
    print("与笔记中的表一致：4 -> 3.2 -> 2.56 -> 2.048 -> 1.638")


# ------------------------------------------- 04 手推一步反向传播
def demo_manual_backprop():
    line("04 手推验证：两层网络一步反向传播")
    x = torch.tensor(1.0)
    w = torch.tensor(2.0, requires_grad=True)
    w2 = torch.tensor(3.0, requires_grad=True)
    target = torch.tensor(10.0)

    z = w * x
    a = torch.relu(z)
    y = w2 * a
    loss = 0.5 * (y - target) ** 2
    loss.backward()

    print(f"前向：z={z.item():.2f}  a={a.item():.2f}  y={y.item():.2f}  L={loss.item():.2f}")
    print(f"反向：dL/dw2={w2.grad.item():.2f}  dL/dw={w.grad.item():.2f}")
    print("笔记手算：dL/dw2=-8, dL/dw=-12 -> 一致")

    lr = 0.1
    with torch.no_grad():
        w -= lr * w.grad
        w2 -= lr * w2.grad
    y_new = w2 * torch.relu(w * x)
    l_new = 0.5 * (y_new - target) ** 2
    print(f"更新后：w={w.item():.2f} w2={w2.item():.2f} y={y_new.item():.2f} L={l_new.item():.2f}")
    print(f"损失从 8.00 降到 {l_new.item():.2f}（与笔记一致）")


# ------------------------------------------------ 06 训练一个小网络
class MLP(nn.Module):
    def __init__(self, use_relu=True):
        super().__init__()
        self.fc1 = nn.Linear(2, 8)
        self.fc2 = nn.Linear(8, 1)
        self.act = nn.ReLU() if use_relu else nn.Identity()

    def forward(self, x):
        return torch.sigmoid(self.fc2(self.act(self.fc1(x))))


def make_data(n=400, seed=0):
    g = torch.Generator().manual_seed(seed)
    x0 = torch.randn(n // 2, 2, generator=g) * 0.5 + torch.tensor([-1.0, -1.0])
    x1 = torch.randn(n // 2, 2, generator=g) * 0.5 + torch.tensor([1.0, 1.0])
    X = torch.cat([x0, x1])
    y = torch.cat([torch.zeros(n // 2), torch.ones(n // 2)]).reshape(-1, 1)
    return X, y


def train_nn(use_relu=True, lr=0.1, epochs=300, seed=0, verbose=False):
    torch.manual_seed(seed)
    X, y = make_data(seed=seed)
    model = MLP(use_relu)
    loss_fn = nn.BCELoss()
    opt = torch.optim.SGD(model.parameters(), lr=lr)

    for epoch in range(epochs):
        pred = model(X)
        loss = loss_fn(pred, y)
        opt.zero_grad()
        loss.backward()
        opt.step()
        if verbose and epoch % 50 == 0:
            acc = ((pred > 0.5).float() == y).float().mean().item()
            print(f"  epoch {epoch:3d}  loss={loss.item():.4f}  acc={acc:.3f}")

    with torch.no_grad():
        pred = model(X)
        acc = ((pred > 0.5).float() == y).float().mean().item()
        final = loss_fn(pred, y).item()
    return final, acc, model


def demo_mlp():
    line("06 实验二：两层网络做二分类（有 ReLU）")
    loss, acc, _ = train_nn(use_relu=True, verbose=True)
    print(f"最终：loss={loss:.4f}  acc={acc:.3f}")

    line("06 自测 1：删掉 ReLU 会怎样")
    loss, acc, _ = train_nn(use_relu=False)
    print(f"最终：loss={loss:.4f}  acc={acc:.3f}")
    print("两团点在对角线上线性可分，所以纯线性模型也能分开；")
    print("换成同心圆/棋盘格数据，没有 ReLU 的网络会彻底失败。见 demo_nonlinear_data()")

    line("06 自测 2：忘记 zero_grad() 会怎样（跑 120 轮）")
    torch.manual_seed(0)
    X, y = make_data()
    model = MLP()
    loss_fn = nn.BCELoss()
    opt = torch.optim.SGD(model.parameters(), lr=0.1)
    for epoch in range(120):
        pred = model(X)
        loss = loss_fn(pred, y)
        # 故意不写 opt.zero_grad()
        loss.backward()
        opt.step()
        if epoch % 20 == 0:
            print(f"  epoch {epoch:3d}  loss={loss.item():.4f}")
    print("梯度不断累加 -> 有效步长越来越大 -> loss 先降后反弹、无法稳定收敛")

    line("06 自测 4：不同学习率的实测结果")
    for lr in (0.1, 5.0, 50.0, 200.0):
        loss, acc, _ = train_nn(lr=lr)
        print(f"  lr={lr:6.1f}  loss={loss:.4f}  acc={acc:.3f}")
    print("注意这个反直觉结果：在这个简单任务上 lr=5 反而比 0.1 收敛得更快。")
    print("原因是 sigmoid + BCELoss 的梯度本身很小，任务又线性可分，容得下大步子。")
    print("lr 过大真正爆掉需要更敏感的网络/数据，但趋势在 200 时已经显现。")


def demo_nonlinear_data():
    line("补充实验：非线性数据（同心圆），证明激活函数不可省")
    torch.manual_seed(0)
    n = 600
    r = torch.rand(n) * 1.0 + 0.2
    theta = torch.rand(n) * 2 * np.pi
    X_all = torch.stack([r * torch.cos(theta), r * torch.sin(theta)], dim=1)
    y_all = (r > 0.8).float().reshape(-1, 1)   # 内圈 0，外圈 1

    for use_relu in (False, True):
        torch.manual_seed(0)
        model = MLP(use_relu)
        loss_fn = nn.BCELoss()
        opt = torch.optim.SGD(model.parameters(), lr=0.5)
        for _ in range(2000):
            pred = model(X_all)
            loss = loss_fn(pred, y_all)
            opt.zero_grad()
            loss.backward()
            opt.step()
        with torch.no_grad():
            acc = ((model(X_all) > 0.5).float() == y_all).float().mean().item()
            final = loss_fn(model(X_all), y_all).item()
        tag = "有 ReLU" if use_relu else "无激活（纯线性）"
        print(f"  {tag:16s} loss={final:.4f}  acc={acc:.3f}")
    print("纯线性只能画一条直线，切不开同心圆；有非线性才能弯着切。")


if __name__ == "__main__":
    demo_dot_product()
    demo_softmax()
    demo_gradient_descent()
    demo_manual_backprop()
    demo_mlp()
    demo_nonlinear_data()
    print("\n全部运行完毕。")
