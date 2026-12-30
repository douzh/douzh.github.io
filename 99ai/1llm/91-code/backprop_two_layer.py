"""03 篇配套：两层网络的反向传播与参数更新。

对应 00-foundations/03-梯度与梯度下降.md 里
"两层网络走一遍：参数是怎么被改掉的"那一节。

网络（两个参数，两层乘）：
    h = w1 * x
    y = w2 * h
    L = (y - t)^2

初始 w1=3, w2=0.5, x=2, t=1  ->  h=6, y=3, L=4
目标：把这个 4 一路降下去。
"""

w1, w2 = 3.0, 0.5
x, t = 2.0, 1.0
lr = 0.01

# ---------- 第 0 轮：把前向和反向的每个中间量都打印出来 ----------
h = w1 * x
y = w2 * h
L = (y - t) ** 2

dL_dy = 2 * (y - t)          # 损失对输出
dL_dw2 = dL_dy * h           # 输出对第二层权重，乘起来
dy_dh = w2
dh_dw1 = x
dL_dw1 = dL_dy * dy_dh * dh_dw1   # 一路连乘到第一层权重

print("== 第 0 轮的前向 ==")
print(f"h = w1*x = {w1} * {x} = {h}")
print(f"y = w2*h = {w2} * {h} = {y}")
print(f"L = (y-t)^2 = ({y}-{t})^2 = {L}")
print()
print("== 第 0 轮的反向（从右往左乘）==")
print(f"dL/dy  = 2(y-t) = {dL_dy}")
print(f"dL/dw2 = dL/dy * h = {dL_dy} * {h} = {dL_dw2}")
print(f"dL/dw1 = dL/dy * w2 * x = {dL_dy} * {dy_dh} * {dh_dw1} = {dL_dw1}")
print()
print(f"更新：w2 <- 0.5 - {lr}*{dL_dw2} = {0.5 - lr*dL_dw2}")
print(f"更新：w1 <- 3.0 - {lr}*{dL_dw1} = {3.0 - lr*dL_dw1}")
print("（两个参数同时改，用的是同一轮改之前的梯度）")
print()

# ---------- 走四轮 ----------
print("== 四轮更新 ==")
print(f"{'轮':<4}{'w1':>9}{'w2':>9}{'y':>9}{'L':>11}")
for step in range(4):
    h = w1 * x
    y = w2 * h
    L = (y - t) ** 2
    print(f"{step:<4}{w1:>9.3f}{w2:>9.3f}{y:>9.3f}{L:>11.4f}")
    dL_dy = 2 * (y - t)
    dL_dw2 = dL_dy * h
    dL_dw1 = dL_dy * w2 * x
    w1 -= lr * dL_dw1
    w2 -= lr * dL_dw2

print()
print("观察：第一轮 w2 动了 0.24，w1 只动了 0.04。")
print("     梯度大的参数迈大步，梯度小的迈小步 —— 自动减速。")
