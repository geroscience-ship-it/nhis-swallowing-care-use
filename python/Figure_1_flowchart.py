# -----------------------------------------------------------------------------
# Figure 1: selection of the study population
#
# Draws the flow chart from the counts in Draft final/Results/Figure_1.csv.
# Output: Fig1.tiff, Figure_1.pdf and Figure_1.png in
# <NHIS_DIR>/Draft final/Tabellen und Abbildungen, 300 dpi.
#
# Run after NHIS_care_use_tables_v3.R, which writes Figure_1.csv.
# -----------------------------------------------------------------------------
import csv, os, sys
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyArrow, Rectangle

DATA = os.environ.get("NHIS_DIR", os.path.expanduser("~/Desktop/NHAT"))
RES = os.path.join(DATA, "Draft final", "Results")
OUT = os.path.join(DATA, "Draft final", "Tabellen und Abbildungen")

rows = {r["step"]: r for r in csv.DictReader(open(os.path.join(RES, "Figure_1.csv"), encoding="utf-8"))}


def g(step, *keys):
    r = rows[step]
    return [int(r[k]) for k in keys]


def f(n):
    return f"{n:,}"


total, t22, t25 = g("Sample adults, NHIS 2022 and 2025", "n", "n_2022", "n_2025")
old, o22, o25 = g("Aged 65 years and older (numeric age)", "n", "n_2022", "n_2025")
sw, s22, s25 = g("Swallowing difficulties in the past 12 months", "n", "n_2022", "n_2025")
valid, v22, v25 = g("Valid response on care use", "n", "n_2022", "n_2025")
ana, a22, a25 = g("Complete data on all model variables", "n", "n_2022", "n_2025")
ana_care = int(rows["Complete data on all model variables"]["n_care"])
only, only_care = g("Swallowing difficulties only", "n", "n_care")
self_, self_care = g("Self-reported interview", "n", "n_care")

# counts that are not in the CSV come from the public-use files and are fixed
EXCL_AGE_YOUNG, EXCL_AGE_UNKNOWN = 34503, 124
EXCL_NO_SW, EXCL_SW_MISSING = 15366, 531

W, H = 1966, 2277          # px at 300 dpi, as in the previous version
DPI = 300
fig = plt.figure(figsize=(W / DPI, H / DPI), dpi=DPI)
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, W); ax.set_ylim(H, 0); ax.axis("off")

INK = "#333333"
EDGE = "#000000"
GREY = "#F4F4F4"
BLUE = "#E7F1FB"
FS = 9.6                   # pt; at 300 dpi that is about 40 px line height
LH = 48                    # line height in px

plt.rcParams["font.family"] = "DejaVu Sans"


def box(x0, y0, x1, y1, lines, fill="white", bold=False):
    ax.add_patch(Rectangle((x0, y0), x1 - x0, y1 - y0, facecolor=fill,
                           edgecolor=EDGE, linewidth=0.55, zorder=2))
    cy = (y0 + y1) / 2
    start = cy - (len(lines) - 1) * LH / 2
    for i, t in enumerate(lines):
        ax.text((x0 + x1) / 2, start + i * LH, t, ha="center", va="center",
                fontsize=FS, color=INK, zorder=3,
                fontweight="bold" if bold else "normal")


def arrow_down(x, y0, y1):
    ax.add_patch(FancyArrow(x, y0, 0, y1 - y0 - 16, width=1.6, head_width=22, head_length=20, length_includes_head=True,
                            facecolor=EDGE, edgecolor=EDGE, zorder=1))


def arrow_right(y, x0, x1):
    
    ax.add_patch(FancyArrow(x0, y, x1 - x0 - 12, 0, width=1.6, head_width=20, head_length=16, length_includes_head=True,
                            facecolor=EDGE, edgecolor=EDGE, zorder=1))


def arrow_diag(x0, y0, x1, y1):
    ax.annotate("", xy=(x1, y1), xytext=(x0, y0),
                arrowprops=dict(arrowstyle="-|>", color=EDGE, linewidth=0.55,
                                mutation_scale=9), zorder=1)


LX0, LX1 = 180, 1148       # main column, widened so the longest label fits
RX0, RX1 = 1190, 1930      # exclusion column
SPINE = (LX0 + LX1) / 2

box(LX0, 108, LX1, 266, [f"NHIS 2022 and 2025 Sample Adults",
                         f"n = {f(total)} ({f(t22)} / {f(t25)})"])
box(LX0, 504, LX1, 662, ["Aged ≥65 years with numeric age",
                         f"n = {f(old)} ({f(o22)} / {f(o25)})"])
box(LX0, 900, LX1, 1058, ["Swallowing difficulties in the past 12 months",
                          f"n = {f(sw)} ({f(s22)} / {f(s25)})"])
box(LX0, 1256, LX1, 1414, ["Valid response on care use",
                           f"n = {f(valid)} ({f(v22)} / {f(v25)})"])
box(LX0, 1593, LX1, 1791, ["Analytic sample",
                           f"n = {f(ana)} ({f(a22)} / {f(a25)})",
                           f"Care use: {f(ana_care)}"], fill=BLUE, bold=True)

box(RX0, 291, RX1, 479, [f"Excluded: n = {f(total - old)}",
                         f"Aged <65 years: {f(EXCL_AGE_YOUNG)}",
                         f"Age unknown: {EXCL_AGE_UNKNOWN}"], fill=GREY)
box(RX0, 687, RX1, 875, [f"Excluded: n = {f(old - sw)}",
                         f"No swallowing difficulties: {f(EXCL_NO_SW)}",
                         f"Response missing: {EXCL_SW_MISSING}"], fill=GREY)
box(RX0, 1088, RX1, 1226, [f"Excluded: n = {sw - valid}",
                           "Care use unknown"], fill=GREY)
box(RX0, 1419, RX1, 1607, [f"Excluded: n = {valid - ana}",
                           "Incomplete data on", "model covariates"], fill=GREY)

for y0, y1 in ((266, 504), (662, 900), (1058, 1256), (1414, 1593)):
    arrow_down(SPINE, y0, y1)
for y in (385, 781, 1157, 1513):
    arrow_right(y, SPINE, RX0)

BY0, BY1 = 1900, 2078
box(36, BY0, 692, BY1, ["Swallowing difficulties only",
                        "(swallowing-specific outcome)",
                        f"n = {f(only)}; care use: {f(only_care)}"])
box(716, BY0, 1372, BY1, ["Self-reported interviews only",
                          "(sensitivity analysis)",
                          f"n = {f(self_)}; care use: {f(self_care)}"])
arrow_diag(SPINE - 30, 1791, 364, BY0)
arrow_diag(SPINE + 30, 1791, 1044, BY0)

ax.text(36, 2200, "Unweighted counts; 2022 / 2025 in parentheses. "
        "NHIS, National Health Interview Survey.",
        ha="left", va="center", fontsize=FS * 0.82, color="#555555")

os.makedirs(OUT, exist_ok=True)
for name in ("Fig1.tiff", "Figure_1.pdf", "Figure_1.png"):
    fig.savefig(os.path.join(OUT, name), dpi=DPI, facecolor="white")
print("written to", OUT)
