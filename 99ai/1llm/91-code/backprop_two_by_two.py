# -*- coding: utf-8 -*-
"""两层、每层两个神经元的反向传播手推示例（05 篇用）。
结构：输入 2 个数 -> 隐藏层 2 个神经元 -> 输出层 2 个神经元 -> 平方损失。
损失 L = (y1 - t1)^2 + (y2 - t2)^2，正确答案 t = (1, 1)。
偏置这一轮都设成 0，先把 8 条线（8 个权重）怎么拿到梯度看明白。
"""
import numpy as np

x = np.array([2.0, 1.0])          # 输入
W1 = np.array([[1.0, 1.0],
               [1.0, -1.0]])      # 第一层权重：h1 = x1 + x2，h2 = x1 - x2
b1 = np.zeros(2)
W2 = np.array([[1.0, 1.0],
               [1.0, -1.0]])      # 输出层权重
b2 = np.zeros(2)
t = np.array([1.0, 1.0])          # 正确答案
lr = 0.01

# 前向
h = W1 @ x + b1
y = W2 @ h + b2
L = float(((y - t) ** 2).sum())

# 反向
dy = 2 * (y - t)                  # 损失对两个输出
dh = W2.T @ dy                    # 两个输出各自回头，把梯度送给两个隐藏神经元（相加）
dW2 = np.outer(dy, h)             # 输出层 4 个权重：自己的梯度 × 自己吃到的输入
dW1 = np.outer(dh, x)             # 第一层 4 个权重：同上
db2, db1 = dy, dh

# 更新
W1n, W2n = W1 - lr * dW1, W2 - lr * dW2
b1n, b2n = b1 - lr * db1, b2 - lr * db2
h2_, y2_ = W1n @ x + b1n, W2n @ (W1n @ x + b1n) + b2n
L2 = float(((y2_ - t) ** 2).sum())

np.set_printoptions(precision=4, suppress=True)
print("输入 x      =", x)
print("隐藏层 h    =", h)
print("输出 y      =", y)
print("损失 L      =", L)
print("dL/dy       =", dy)
print("dL/dh       =", dh)
print("dL/dW2      =\n", dW2)
print("dL/dW1      =\n", dW1)
print("dL/db2      =", db2, " dL/db1 =", db1)
print("更新后 W1   =\n", W1n)
print("更新后 W2   =\n", W2n)
print("更新后 h    =", h2_, " y =", y2_)
print("更新后损失  =", L2)
print("参数总数    =", W1.size + b1.size + W2.size + b2.size)
