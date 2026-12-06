# Draws the project DAG (lecture-style letter nodes). X is boxed = adjustment set.
# Run: python3 R/dag_figure.py  -> output/fig_dag.png
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyArrowPatch, Rectangle

fig, ax = plt.subplots(figsize=(8, 4.2))
ax.axis("off"); ax.set_xlim(0, 10); ax.set_ylim(0.2, 5.3)
P = {"Z": (2.2, 4.4), "X": (1.0, 2.2), "A": (3.6, 2.2), "M": (6.0, 3.0), "Y": (8.6, 2.2), "U": (6.0, 4.8)}
g = "#888888"
for k, (x, y) in P.items():
    ax.text(x, y, f"${k}$", fontsize=24, ha="center", va="center", color=g if k in "UM" else "black")
ax.add_patch(Rectangle((P["X"][0] - 0.36, P["X"][1] - 0.38), 0.72, 0.76, fill=False, lw=1.6))

def arr(a, b, rad=0.0, dashed=False, color="black"):
    ax.add_patch(FancyArrowPatch(P[a], P[b], arrowstyle="-|>", mutation_scale=18, lw=1.4,
                                 shrinkA=18, shrinkB=18, connectionstyle=f"arc3,rad={rad}",
                                 color=color, ls="--" if dashed else "-"))

arr("X", "A"); arr("A", "Y"); arr("X", "Y", rad=0.45); arr("Z", "A"); arr("X", "Z")
arr("A", "M", dashed=True, color=g); arr("M", "Y", dashed=True, color=g)
arr("U", "A", dashed=True, color=g); arr("U", "Y", dashed=True, color=g)
plt.tight_layout(); plt.savefig("output/fig_dag.png", dpi=200, transparent=True)
