"""
生成 00-foundations/02 篇「余弦相似度」的配图。

运行：
    $py = "C:\\Users\\douzh\\.pyenv\\pyenv-win\\versions\\3.12.8\\python.exe"
    & $py "D:\\mycloud\\0pnbase\\kb-main\\99ai\\1llm\\91-code\\make_cosine_figures.py"

输出到 assets/：
    cos-angle.png    夹角就是相似度
    cos-curve.png    cos 值随夹角变化
    cos-length.png   长度不影响余弦
    cos-highdim.png  高维随机向量的余弦分布
"""

import os
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Arc

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
plt.rcParams["axes.unicode_minus"] = False
plt.rcParams["svg.fonttype"] = "path"

OUT = r"D:\mycloud\0pnbase\kb-main\99ai\1llm\assets"
os.makedirs(OUT, exist_ok=True)

BLUE, GREEN, RED, GRAY = "#2f6fb3", "#3f9e6d", "#c2453f", "#8a8f98"


def fig_angle():
    """三个向量、两个夹角：夹角越小余弦越大。"""
    fig, ax = plt.subplots(figsize=(7.2, 6.0), dpi=200)

    vecs = {
        "a": np.array([3.0, 0.9]),
        "b": np.array([2.2, 2.2]),
        "c": np.array([-0.5, 2.6]),
    }
    colors = {"a": BLUE, "b": GREEN, "c": RED}

    for name, v in vecs.items():
        ax.annotate(
            "", xy=v, xytext=(0, 0),
            arrowprops=dict(arrowstyle="-|>", color=colors[name], lw=2.6,
                            shrinkA=0, shrinkB=0, mutation_scale=18),
        )
        off = 0.16 * v / np.linalg.norm(v)
        ax.text(*(v + off), name, color=colors[name], fontsize=15,
                fontweight="bold", ha="center", va="center")

    def angle_of(v):
        return np.degrees(np.arctan2(v[1], v[0]))

    def cos_of(u, w):
        return float(u @ w / (np.linalg.norm(u) * np.linalg.norm(w)))

    aa = angle_of(vecs["a"])
    ab = angle_of(vecs["b"])
    ac = angle_of(vecs["c"])

    ax.add_patch(Arc((0, 0), 1.7, 1.7, theta1=aa, theta2=ab, color=GREEN, lw=1.6, alpha=0.75))
    ax.add_patch(Arc((0, 0), 3.6, 3.6, theta1=aa, theta2=ac, color=RED, lw=1.6, alpha=0.55))

    ax.text(1.28, 0.30, f"夹角 {ab - aa:.0f}°\ncos = {cos_of(vecs['a'], vecs['b']):.2f}",
            color=GREEN, fontsize=11.5, ha="left", va="center",
            bbox=dict(boxstyle="round,pad=0.3", fc="white", ec="none", alpha=0.9))
    ax.text(-1.15, 1.9, f"夹角 {ac - aa:.0f}°\ncos = {cos_of(vecs['a'], vecs['c']):.2f}",
            color=RED, fontsize=11.5, ha="center", va="center",
            bbox=dict(boxstyle="round,pad=0.3", fc="white", ec="none", alpha=0.9))

    # 坐标轴
    ax.annotate("", xy=(4.1, 0), xytext=(-1.9, 0),
                arrowprops=dict(arrowstyle="->", color=GRAY, lw=1.2))
    ax.annotate("", xy=(0, 3.4), xytext=(0, -0.7),
                arrowprops=dict(arrowstyle="->", color=GRAY, lw=1.2))

    ax.set_xlim(-2.1, 4.3)
    ax.set_ylim(-0.9, 3.6)
    ax.set_aspect("equal")
    ax.grid(alpha=0.18, linestyle=":")
    ax.set_title("余弦相似度只看向量之间的夹角，不看长度", fontsize=14, pad=14)
    ax.set_xlabel("特征 1")
    ax.set_ylabel("特征 2")
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)

    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "cos-angle.svg"), bbox_inches="tight")
    fig.savefig(os.path.join(OUT, "cos-angle.png"), bbox_inches="tight")
    plt.close(fig)


def fig_curve():
    """cos 随夹角变化：正、零、负三段。"""
    fig, ax = plt.subplots(figsize=(8.4, 5.0), dpi=200)

    th = np.linspace(0, 180, 721)
    y = np.cos(np.radians(th))

    ax.fill_between(th, y, 0, where=(y >= 0), color=BLUE, alpha=0.16)
    ax.fill_between(th, y, 0, where=(y < 0), color=RED, alpha=0.16)
    ax.plot(th, y, color="#333", lw=2.4)
    ax.axhline(0, color=GRAY, lw=1.0)
    ax.axvline(90, color=GRAY, lw=1.0, linestyle="--")

    # (角度, 余弦值, x偏移, y偏移, 水平对齐)
    marks = [
        (0, 1.0, 8, -34, "left"),
        (30, 0.87, 0, 14, "center"),
        (60, 0.5, 0, 14, "center"),
        (90, 0.0, 0, -32, "center"),
        (120, -0.5, 0, -32, "center"),
        (180, -1.0, -10, 16, "right"),
    ]
    for t, v, dx, dy, ha in marks:
        ax.plot([t], [v], "o", color="#333", ms=5)
        ax.annotate(f"{t}°\n{v:+.2f}", (t, v), textcoords="offset points",
                    xytext=(dx, dy), ha=ha, va="bottom" if dy > 0 else "top",
                    fontsize=9.5, color="#333",
                    bbox=dict(boxstyle="round,pad=0.25", fc="white", ec="none", alpha=0.85))

    ax.text(40, 0.30, "同向：越接近 1 越像", color=BLUE, fontsize=12, ha="center")
    ax.text(142, -0.30, "反向：趋近 -1", color=RED, fontsize=12, ha="center")

    ax.set_xlim(-4, 184)
    ax.set_ylim(-1.18, 1.28)
    ax.set_xticks(range(0, 181, 30))
    ax.set_yticks([-1, -0.5, 0, 0.5, 1])
    ax.set_xlabel("两个向量的夹角 θ（度）")
    ax.set_ylabel("cos θ")
    ax.set_title("余弦值只在 -1 到 1 之间：符号告诉你方向，大小告诉你有多像", fontsize=13, pad=12)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    ax.grid(alpha=0.15, linestyle=":")

    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "cos-curve.svg"), bbox_inches="tight")
    fig.savefig(os.path.join(OUT, "cos-curve.png"), bbox_inches="tight")
    plt.close(fig)


def fig_length():
    """同向不同长度：余弦都是 1，内积差 4 倍。"""
    fig, ax = plt.subplots(figsize=(7.4, 5.4), dpi=200)
    PURPLE = "#9a6ac4"
    a = np.array([2.0, 1.0])
    u = a / np.linalg.norm(a)
    n = np.array([-u[1], u[0]])          # 垂直方向：把三条线错开，避免完全重叠看不见

    rays = [
        (0.5, -0.18, "b = 0.5a", GREEN, 2.5),
        (1.0, 0.00, "a", "#5f6368", 5.0),
        (2.0, 0.18, "c = 2a", PURPLE, 10.0),
    ]

    for scale, off, label, color, dot in rays:
        s = n * off
        end = u * (np.linalg.norm(a) * scale) + s
        ax.annotate("", xy=end, xytext=s,
                    arrowprops=dict(arrowstyle="-|>", color=color, lw=2.6,
                                    shrinkA=0, shrinkB=0, mutation_scale=16), zorder=3)
        ax.plot(*s, "o", ms=5, color=color, zorder=4)

        if end[0] > 3.6:
            tx, ty, ha, va = end[0] - 0.05, end[1] + 0.26, "right", "bottom"
        elif scale < 1:
            tx, ty, ha, va = end[0] + 0.10, end[1] - 0.16, "left", "top"
        else:
            tx, ty, ha, va = end[0] + 0.12, end[1] - 0.14, "left", "top"
        ax.text(tx, ty, f"{label}\n内积 {dot:g}", color=color,
                fontsize=11.5, ha=ha, va=va, zorder=5)

    ax.text(0.10, -0.62,
            "三条线方向完全相同（夹角 0°），为了看清长度差异做了微小视觉错开\n"
            "→ 两两余弦都是 1.00，内积却是 2.5 / 5.0 / 10.0：差别全在长度上",
            fontsize=11, color="#333", ha="left", va="center",
            bbox=dict(boxstyle="round,pad=0.5", fc="#f6f7f9", ec="#c9ced6"), zorder=5)

    ax.set_xlim(-0.5, 5.0)
    ax.set_ylim(-1.0, 2.9)
    ax.set_aspect("equal")
    ax.axis("off")

    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "cos-length.svg"), bbox_inches="tight")
    fig.savefig(os.path.join(OUT, "cos-length.png"), bbox_inches="tight")
    plt.close(fig)


def fig_highdim():
    """维度越高，随机向量越接近垂直。"""
    fig, ax = plt.subplots(figsize=(8.4, 5.2), dpi=200)
    rng = np.random.default_rng(0)
    n_pairs = 20000
    dims = [3, 10, 100, 1000]
    colors = ["#c2453f", "#d98b3f", "#3f9e6d", "#2f6fb3"]

    for d, c in zip(dims, colors):
        X = rng.standard_normal((n_pairs, d))
        Y = rng.standard_normal((n_pairs, d))
        cos = (X * Y).sum(1) / (np.linalg.norm(X, axis=1) * np.linalg.norm(Y, axis=1))
        ax.hist(cos, bins=80, density=True, alpha=0.55, color=c,
                label=f"d = {d}  标准差 ≈ {cos.std():.3f}")

    ax.axvline(0, color="#333", lw=1.2)
    ax.set_xlim(-1, 1)
    ax.set_xlabel("随机两向量的余弦相似度")
    ax.set_ylabel("概率密度")
    ax.set_title("维度越高，随机向量越接近「垂直」——高维里余弦 0.2 已经不算低",
                 fontsize=12.5, pad=12)
    ax.legend(fontsize=9.5, framealpha=0.9)
    ax.grid(alpha=0.15, linestyle=":")
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)

    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "cos-highdim.svg"), bbox_inches="tight")
    fig.savefig(os.path.join(OUT, "cos-highdim.png"), bbox_inches="tight")
    plt.close(fig)


if __name__ == "__main__":
    fig_angle()
    fig_curve()
    fig_length()
    fig_highdim()
    print("已生成：")
    for f in ("cos-angle.png", "cos-curve.png", "cos-length.png", "cos-highdim.png"):
        p = os.path.join(OUT, f)
        print(f"  {p}  {os.path.getsize(p)/1024:.0f} KB")


