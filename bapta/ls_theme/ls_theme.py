"""
LS theme suite -- Python / matplotlib.

Companion to R/ls_theme.R. Both read ls_tokens.json, so a change to the token
file propagates to both languages.

Usage (interactive):
    import ls_theme as ls
    ls.use("print")                       # global default
    fig, ax = plt.subplots(figsize=ls.figsize("single"))
    ...
    ls.save(fig, "fig.pdf", width_mm="single")

Usage (automation): run `python ls_theme.py --write-rc .` once. matplotlib
auto-loads a `matplotlibrc` found in the working directory, so any generated
script is on-theme with zero imports.

Requires: matplotlib. Nothing else.
"""

from __future__ import annotations

import json
import os
import warnings
from contextlib import contextmanager
from pathlib import Path

import matplotlib as mpl
from cycler import cycler

MM_PER_IN = 25.4

# --------------------------------------------------------------------------- #
# tokens
# --------------------------------------------------------------------------- #

_FALLBACK = {
    "font": {"stack": ["Arial", "Helvetica", "Helvetica Neue", "Carlito", "Liberation Sans", "DejaVu Sans"]},
    "contexts": {
        "print":       {"base_size_pt": 7.0,  "line_pt": 0.5, "tick_len_pt": 2.0, "point_pt": 3.0, "geom_line_pt": 0.8, "ref_panel_mm": 77},
        "print_large": {"base_size_pt": 9.0,  "line_pt": 0.6, "tick_len_pt": 2.5, "point_pt": 3.5, "geom_line_pt": 1.0, "ref_panel_mm": 105},
        "slide":       {"base_size_pt": 14.0, "line_pt": 1.0, "tick_len_pt": 4.0, "point_pt": 6.0, "geom_line_pt": 1.6, "ref_panel_mm": 231},
        "poster":      {"base_size_pt": 20.0, "line_pt": 1.5, "tick_len_pt": 5.0, "point_pt": 8.0, "geom_line_pt": 2.2, "ref_panel_mm": 368},
        "screen":      {"base_size_pt": 11.0, "line_pt": 0.8, "tick_len_pt": 3.0, "point_pt": 4.5, "geom_line_pt": 1.2, "ref_panel_mm": 102},
    },
    "scale": {"axis_title": 1.0, "legend_text": 0.95, "legend_title": 0.95,
              "strip_text": 1.0, "plot_title": 1.15, "annotation": 0.9},
    "palette": {
        "names": ["blue", "coral", "gold", "slate", "mint", "lilac", "teal", "rose"],
        "pastel": ["#7BAFEF", "#E09994", "#EDCC8B", "#AEBEC6",
                   "#B7DFC0", "#BAA3C4", "#68CBCD", "#F9B3CF"],
        "deep": ["#005E99", "#A52C33", "#997602", "#4E6C7A",
                 "#418E5A", "#704A84", "#057477", "#C14381"],
        "okabe_ito": ["#000000", "#E69F00", "#56B4E9", "#009E73",
                      "#F0E442", "#0072B2", "#D55E00", "#CC79A7"],
        "max_recommended": 5, "max_usable": 6,
        "sequential_py": "viridis", "diverging_py": "RdBu_r",
    },
    "semantic": {
        "control":   {"fill": "#AEBEC6", "line": "#4E6C7A"},
        "case":      {"fill": "#E09994", "line": "#A52C33"},
        "wt":        {"fill": "#AEBEC6", "line": "#4E6C7A"},
        "mutant":    {"fill": "#7BAFEF", "line": "#005E99"},
        "isogenic":  {"fill": "#B7DFC0", "line": "#418E5A"},
        "vehicle":   {"fill": "#AEBEC6", "line": "#4E6C7A"},
        "drug":      {"fill": "#B7DFC0", "line": "#418E5A"},
        "highlight": {"fill": "#F9B3CF", "line": "#C14381"},
        "muted":     {"fill": "#E4E4E4", "line": "#8C8C8C"},
    },
    "geom": {"bar_width": 0.6, "point_width": 0.25, "point_alpha": 0.9,
             "point_method": "quasirandom", "point_stroke": "#000000",
             "point_stroke_width_frac": 0.5,
             "error": "se", "error_width_frac": 0.3, "error_colour": "#000000",
             "mean_colour": None,
             "bar_fill": "#DCE4E9",
             "crossbar_width_frac": 0.8, "crossbar_error_width_frac": 0.45,
             "mean_lw_scale": 1.6,
             "violin_width": 0.7, "violin_trim": True, "violin_alpha": 1.0,
             "violin_points_default": "quasirandom",
              "violin_crossbar_width_frac": 0.45, "violin_scale": "width",
              "box_width": 0.5, "box_alpha": 1.0,
              "box_points_default": "quasirandom",
              "box_mean": True,
              "ribbon_alpha": 0.25,
              "ribbon_error": "se",
              "paired_line_colour": "#8C8C8C",
              "paired_line_alpha": 0.5},
    "stroke": {"scale_with_panel": True, "chrome_per_pt_mm": 1.6, "min_pt": 0.25, "max_scale": 2.0},
    "axes": {"border": True, "grid": "none", "ticks": "out"},
    "figure": {"width_mm": {"single": 89, "onehalf": 120, "double": 183,
                            "slide": 254, "poster": 400},
               "default_aspect": 0.75, "dpi_raster": 600, "dpi_screen": 150},
    "colors": {"fg": "#000000", "bg": "#FFFFFF", "grid": "#DDDDDD", "annotation": "#4D4D4D"},
}

_TOKENS: dict | None = None


def _deep_update(base: dict, new: dict) -> dict:
    for k, v in new.items():
        if isinstance(v, dict) and isinstance(base.get(k), dict):
            _deep_update(base[k], v)
        else:
            base[k] = v
    return base


def _find_tokens() -> Path | None:
    here = Path(__file__).resolve().parent
    cands = [
        Path(os.environ["LS_TOKENS"]) if os.environ.get("LS_TOKENS") else None,
        Path.cwd() / "ls_tokens.json",
        here / "ls_tokens.json",
        here.parent / "ls_tokens.json",
    ]
    for c in cands:
        if c and c.is_file():
            return c
    return None


def tokens(refresh: bool = False) -> dict:
    """Load (and cache) the shared token file; fall back to embedded defaults."""
    global _TOKENS
    if _TOKENS is not None and not refresh:
        return _TOKENS
    tok = json.loads(json.dumps(_FALLBACK))  # deep copy
    p = _find_tokens()
    if p is not None:
        _deep_update(tok, json.loads(p.read_text()))
    _TOKENS = tok
    return tok


def _ctx(context: str | None = None) -> dict:
    tok = tokens()
    context = context or os.environ.get("LS_CONTEXT", "print")
    if context not in tok["contexts"]:
        raise KeyError(f"Unknown context {context!r}. Available: {list(tok['contexts'])}")
    return {**tok["contexts"][context], "name": context}


def font_family(warn: bool = False) -> list[str]:
    """Token font stack, reordered so an installed font comes first."""
    from matplotlib import font_manager
    stack = tokens()["font"]["stack"]
    have = {f.name for f in font_manager.fontManager.ttflist}
    hits = [f for f in stack if f in have]
    if not hits and warn:
        warnings.warn(f"None of {stack} is installed; matplotlib will fall back "
                      f"to {mpl.rcParams['font.sans-serif'][0]}.")
    return hits + [f for f in stack if f not in hits]


# --------------------------------------------------------------------------- #
# colour
# --------------------------------------------------------------------------- #

def palette(n=None, tier="deep", name=None):
    """Discrete palette.

    tier: "deep" for lines/points/outlines, "pastel" for fills. Same hues in
    both tiers, so a pastel bar and its deep outline read as one colour.
    name: pass "okabe_ito" to use the classic palette instead.
    """
    tok = tokens()
    p = tok["palette"][name or tier]
    if n is None:
        return list(p)
    if n > tok["palette"]["max_usable"] and name is None:
        warnings.warn(
            f"LS palette: {n} categories requested. Colour-vision separation "
            f"degrades badly past {tok['palette']['max_usable']}; consider "
            f"faceting or direct labelling instead.", stacklevel=2)
    return list(p[:n]) if n <= len(p) else [p[i % len(p)] for i in range(n)]


def col(*keys, tier="line"):
    """Semantic colours. tier="line" (points/lines/outlines) or "fill".

    col('case')                 -> '#A52C33'
    col('control', 'case')      -> {'control': ..., 'case': ...}
    col('control', tier='fill') -> '#AEBEC6'
    """
    sem = tokens()["semantic"]
    missing = [k for k in keys if k not in sem]
    if missing:
        raise KeyError(f"Unknown semantic colour(s) {missing}. Available: {list(sem)}")
    if len(keys) == 1:
        return sem[keys[0]][tier]
    return {k: sem[k][tier] for k in keys}


# --------------------------------------------------------------------------- #
# rcParams
# --------------------------------------------------------------------------- #

def panel_width(width_mm="single", ncol=1, context: str | None = None) -> float:
    """Width of ONE panel, in mm, for a figure of `width_mm` with `ncol` columns.

    The non-panel chrome -- y tick labels, axis title, margins -- scales with the
    font, and measuring rendered figures in both languages showed it tracks the
    base size almost exactly at `chrome_per_pt_mm` mm per point (12 mm at 7 pt,
    22 mm at 14 pt). Each column carries its own chrome, which is why a
    two-column 183 mm figure has roughly the same panel width as a one-column
    89 mm figure -- and should therefore get the same stroke weight.
    """
    tok = tokens()
    c = _ctx(context)
    chrome = tok["stroke"]["chrome_per_pt_mm"] * c["base_size_pt"]
    return max(_width_mm(width_mm) / max(int(ncol), 1) - chrome, 1.0)


def stroke_scale(panel_width_mm: float | None, context: str | None = None) -> float:
    """Stroke multiplier for a panel of the given width.

    1.0 when the panel is the size the context was calibrated for, so passing
    nothing changes nothing. Clamped so a small panel never drops below the
    token `min_pt` -- a hairline that survives on screen can disappear in print.
    """
    tok = tokens()
    st = tok.get("stroke", {})
    if panel_width_mm is None or not st.get("scale_with_panel", True):
        return 1.0
    c = _ctx(context)
    ref = c.get("ref_panel_mm")
    if not ref:
        return 1.0
    s = float(panel_width_mm) / float(ref)
    s = min(s, st.get("max_scale", 2.0))
    floor = st.get("min_pt", 0.25) / c["line_pt"]
    return max(s, floor)


def rc(context: str | None = None,
       base_size: float | None = None,
       grid: str | None = None,
       border: bool | None = None,
       constrained: bool = True,
       panel_width_mm: float | None = None) -> dict:
    """Build the rcParams dict for a context. Unknown keys (older matplotlib)
    are dropped silently rather than raising.

    `border=True` (the default, from tokens["axes"]["border"]) draws a full box
    around the panel -- all four spines. Pass border=False for L-shaped axes,
    left and bottom only.
    """
    tok = tokens()
    ax = tok.get("axes", {"border": True, "grid": "none", "ticks": "out"})
    grid = ax.get("grid", "none") if grid is None else grid
    border = ax.get("border", True) if border is None else border
    c = _ctx(context)
    s = tok["scale"]
    fg, bg, gcol = tok["colors"]["fg"], tok["colors"]["bg"], tok["colors"]["grid"]

    bs = base_size if base_size is not None else c["base_size_pt"]
    k = bs / c["base_size_pt"]              # keep strokes proportional to text
    # Stroke also tracks panel width: a 40 mm panel in a 4-up grid should not
    # carry the same 0.5 pt frame as a 77 mm single-column panel. Text, tick
    # length and marker size are deliberately NOT scaled -- they are set by the
    # context and by legibility at the final print size, not by panel geometry.
    line = c["line_pt"] * k * stroke_scale(panel_width_mm, context)
    tick = c["tick_len_pt"] * k

    params = {
        # ---- figure & output ----
        "figure.facecolor": bg, "figure.edgecolor": bg,
        "figure.dpi": tok["figure"]["dpi_screen"],
        "figure.constrained_layout.use": constrained,
        "figure.autolayout": False,
        "figure.titlesize": bs * s["plot_title"], "figure.titleweight": "bold",
        "figure.labelsize": bs * s["axis_title"],
        "savefig.dpi": tok["figure"]["dpi_raster"],
        "savefig.facecolor": bg, "savefig.edgecolor": bg,
        "savefig.bbox": "standard",          # NOT "tight": it silently changes size
        "savefig.pad_inches": 0.0,
        "savefig.transparent": False,
        "pdf.fonttype": 42, "ps.fonttype": 42,   # editable text in Illustrator
        "svg.fonttype": "none",

        # ---- typography ----
        "font.family": "sans-serif",
        "font.sans-serif": font_family(),
        "font.size": bs,
        "text.color": fg,
        "axes.unicode_minus": True,

        # ---- axes ----
        "axes.facecolor": bg, "axes.edgecolor": fg, "axes.linewidth": line,
        "axes.spines.left": True, "axes.spines.bottom": True,
        "axes.spines.top": border, "axes.spines.right": border,
        "axes.labelcolor": fg, "axes.labelsize": bs * s["axis_title"],
        "axes.labelpad": bs * 0.55,
        "axes.titlesize": bs * s["strip_text"], "axes.titleweight": "bold",
        # Left, to match R's plot.title hjust = 0. A centred panel title reads as
        # a figure caption; a left-aligned one reads as a panel heading, which is
        # what it is once the figure is a grid of panels.
        "axes.titlepad": bs * 0.5, "axes.titlelocation": "left",
        "axes.axisbelow": True,
        "axes.prop_cycle": cycler(color=palette(tier="deep")),
        "axes.formatter.useoffset": False,
        "axes.formatter.use_mathtext": True,
        "axes.formatter.limits": (-3, 4),
        "axes.grid": grid != "none",
        "axes.grid.axis": grid if grid in ("x", "y") else "both",
        "grid.color": gcol, "grid.linewidth": line * 0.6, "grid.alpha": 1.0,
        "grid.linestyle": "-",

        # ---- ticks ----
        "xtick.color": fg, "ytick.color": fg,
        "xtick.labelcolor": fg, "ytick.labelcolor": fg,
        "xtick.labelsize": bs, "ytick.labelsize": bs,
        "xtick.direction": "out", "ytick.direction": "out",
        "xtick.major.size": tick, "ytick.major.size": tick,
        "xtick.minor.size": tick * 0.6, "ytick.minor.size": tick * 0.6,
        "xtick.major.width": line, "ytick.major.width": line,
        "xtick.minor.width": line * 0.8, "ytick.minor.width": line * 0.8,
        "xtick.major.pad": bs * 0.35, "ytick.major.pad": bs * 0.35,
        "xtick.minor.visible": False, "ytick.minor.visible": False,
        "xtick.top": False, "ytick.right": False,

        # ---- legend ----
        "legend.frameon": False,
        "legend.fontsize": bs * s["legend_text"],
        "legend.title_fontsize": bs * s["legend_title"],
        "legend.handlelength": 1.4, "legend.handletextpad": 0.5,
        "legend.labelspacing": 0.35, "legend.columnspacing": 1.0,
        "legend.borderaxespad": 0.4, "legend.borderpad": 0.3,
        "legend.markerscale": 1.0,

        # ---- geometry defaults ----
        "lines.linewidth": c["geom_line_pt"] * k,
        "lines.markersize": c["point_pt"] * k,
        "lines.markeredgewidth": line * 0.8,
        "lines.solid_capstyle": "butt",
        "patch.linewidth": line, "patch.edgecolor": fg,
        "patch.force_edgecolor": False, "patch.facecolor": tok["geom"]["bar_fill"],
        "hatch.linewidth": line,
        "errorbar.capsize": tick,
        "boxplot.boxprops.linewidth": line,
        "boxplot.whiskerprops.linewidth": line,
        "boxplot.capprops.linewidth": line,
        "boxplot.medianprops.linewidth": line * 1.6,
        "boxplot.flierprops.markersize": c["point_pt"] * k,
        "boxplot.medianprops.color": fg,
        "image.cmap": tok["palette"]["sequential_py"],
        "image.interpolation": "nearest",
        "image.origin": "lower",
    }
    return {kk: vv for kk, vv in params.items() if kk in mpl.rcParams}


def use(context: str | None = None, **kwargs) -> None:
    """Apply the theme globally (equivalent of R's ls_theme_set())."""
    mpl.rcParams.update(rc(context, **kwargs))


@contextmanager
def theme(context: str | None = None, **kwargs):
    """Temporary theme: `with ls.theme('slide'): ...`"""
    with mpl.rc_context(rc(context, **kwargs)):
        yield


# --------------------------------------------------------------------------- #
# sizing & output
# --------------------------------------------------------------------------- #

def _width_mm(width_mm) -> float:
    named = tokens()["figure"]["width_mm"]
    if isinstance(width_mm, str):
        if width_mm not in named:
            raise KeyError(f"Unknown width {width_mm!r}. Named widths: "
                           f"{ {k: v for k, v in named.items()} }, "
                           "or pass a number in mm.")
        return float(named[width_mm])
    w = float(width_mm)
    if not w > 0:
        raise ValueError(f"width_mm must be positive, got {w}")
    return w


def figsize(width_mm="single", height_mm=None, aspect=None) -> tuple[float, float]:
    """Physical figure size in inches (matplotlib's unit) from mm."""
    w = _width_mm(width_mm)
    if height_mm is None:
        aspect = aspect if aspect is not None else tokens()["figure"]["default_aspect"]
        height_mm = w * aspect
    return (w / MM_PER_IN, height_mm / MM_PER_IN)


def set_size(fig, width_mm="single", height_mm=None, aspect=None) -> None:
    fig.set_size_inches(*figsize(width_mm, height_mm, aspect))


def save(fig, path, width_mm=None, height_mm=None, aspect=None,
         dpi=None, transparent=False, **kwargs) -> Path:
    """Save at an exact physical size. Deliberately does NOT use
    bbox_inches='tight', which would change the width you asked for."""
    if width_mm is not None:
        set_size(fig, width_mm, height_mm, aspect)
    dpi = dpi or tokens()["figure"]["dpi_raster"]
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=dpi, transparent=transparent, **kwargs)
    return path.resolve()


def panels(nrow=1, ncol=1, width_mm="double", height_mm=None, aspect=None,
           tags=True, tag_start="A", scale_stroke=True, **kwargs):
    """A tagged multi-panel figure at an exact physical size.

    The counterpart of R's `ls_panel()`. `width_mm` is the width of the WHOLE
    figure, so a two-column grid at "double" gives two ~91 mm panels, not two
    183 mm ones -- which is the mistake that makes assembled figures come back
    from a journal at the wrong scale.

    Returns (fig, axes) with axes always 2-D, so axes[0, 0] works even for a
    1x1 grid and panel code does not change shape with the layout.

    Stroke weight is rescaled for the panel size this grid implies and applied
    to the global rcParams, because barplot()/dotplot()/violinplot() read
    `axes.linewidth` when they are called -- which is after this returns. Pass
    `scale_stroke=False` to keep the context's stroke unchanged.
    """
    import matplotlib.pyplot as plt

    if scale_stroke:
        mpl.rcParams.update(rc(panel_width_mm=panel_width(width_mm, ncol)))
    fig, axes = plt.subplots(nrow, ncol, squeeze=False,
                             figsize=figsize(width_mm, height_mm, aspect),
                             **kwargs)
    if tags:
        for i, ax in enumerate(axes.flat):
            panel_label(ax, _tag(tag_start, i))
    return fig, axes


def _tag(start, i):
    """Panel tag i places after `start`: A, B, ... Z, AA, AB, ...

    chr(ord('A') + i) walks straight off the end of the alphabet into '[' and
    '\\' on a grid with more than 26 panels.
    """
    if not (len(start) == 1 and start.isalpha()):
        return f"{start}{i + 1}"
    base, upper = ord(start.lower()), start.isupper()
    n, out = (base - ord('a')) + i, ""
    while True:
        out = chr(ord('a') + n % 26) + out
        n = n // 26 - 1
        if n < 0:
            break
    return out.upper() if upper else out


def panel_label(ax, text, x=-0.02, y=1.02, **kwargs) -> None:
    """Multi-panel label ('A', 'B', ...) in axes-fraction coordinates."""
    kw = dict(ha="right", va="bottom", fontweight="bold",
              fontsize=mpl.rcParams["font.size"] * tokens()["scale"]["plot_title"],
              transform=ax.transAxes)
    kw.update(kwargs)
    ax.text(x, y, text, **kw)


# --------------------------------------------------------------------------- #
# plot types
# --------------------------------------------------------------------------- #

def _van_der_corput(n, base=2):
    out = []
    for i in range(1, n + 1):
        f, r, k = 1.0, 0.0, i
        while k > 0:
            f /= base
            r += f * (k % base)
            k //= base
        out.append(r)
    return np().array(out)


def _np():
    import numpy as _n
    return _n


def np():                      # lazy import so the module has no hard numpy dep
    return _np()


def point_offsets(y, width=None, method=None, seed=1):
    """Horizontal offsets for overlaying individual observations.

    "quasirandom" (default) -- deterministic van der Corput sequence scaled by
    local density; the same data always produce the same figure. "beeswarm" --
    deterministic histogram packing. "jitter" -- seeded RNG.

    `width` is the TOTAL spread of the cloud (so 0.25 means +/-0.125).
    """
    n_ = np()
    y = n_.asarray(y, float)
    tok = tokens()
    width = tok["geom"]["point_width"] if width is None else width
    method = method or tok["geom"]["point_method"]
    n = y.size
    if n == 0:
        return n_.zeros(0)
    if n == 1:
        return n_.zeros(1)

    if method == "jitter":
        rng = n_.random.default_rng(seed)
        return rng.uniform(-width / 2, width / 2, n)

    if method == "beeswarm":
        edges = n_.histogram_bin_edges(y, bins="auto")
        idx = n_.clip(n_.digitize(y, edges) - 1, 0, len(edges) - 2)
        off = n_.zeros(n)
        counts = n_.bincount(idx)
        step = width / max(counts.max(), 1)
        for b in n_.unique(idx):
            m = n_.where(idx == b)[0]
            m = m[n_.argsort(y[m])]
            k = len(m)
            pos = (n_.arange(k) - (k - 1) / 2) * step
            off[m] = pos
        return off

    # quasirandom: density-weighted, deterministic
    order = n_.argsort(y)
    q = _van_der_corput(n) * 2 - 1                    # in [-1, 1)
    spread = y.std()
    if spread == 0:
        dens = n_.ones(n)
    else:
        h = 1.06 * spread * n ** (-1 / 5)             # Silverman bandwidth
        h = h if h > 0 else 1.0
        d = n_.exp(-0.5 * ((y[:, None] - y[None, :]) / h) ** 2).sum(1)
        dens = d / d.max()
    off = n_.zeros(n)
    off[order] = q * (width / 2)
    return off * dens


def _err(vals, kind):
    """(mean, half-width). Returns NaN for the half-width when it is undefined.

    Spread is undefined for n < 2, so this returns NaN rather than 0. A
    zero-length error bar would claim zero uncertainty from a single
    observation, which is a lie; the callers skip drawing a bar for NaN. R
    behaves the same way -- ggplot2 drops the row.
    """
    n_ = np()
    v = n_.asarray(vals, float)
    v = v[n_.isfinite(v)]
    if v.size == 0:
        return n_.nan, n_.nan
    m = float(v.mean())
    if v.size < 2:
        return m, n_.nan
    if kind == "sd":
        e = v.std(ddof=1)
    elif kind == "ci":
        from math import sqrt
        try:
            from scipy import stats as _st
            t = _st.t.ppf(0.975, len(v) - 1)
        except Exception:
            t = 1.96
        e = t * v.std(ddof=1) / sqrt(len(v))
    else:
        e = v.std(ddof=1) / (len(v) ** 0.5)
    return m, float(e)


def _point_alpha(g, point_alpha):
    """Points go opaque as soon as a contour is drawn.

    matplotlib applies `alpha` to the marker edge as well as its face, so a
    translucent point means a translucent contour that picks up whatever is
    beneath it. R has the same problem for the opposite reason -- there the
    contour is a disc drawn underneath, and a translucent point lets its colour
    bleed through. Either way the contour is already doing the overplotting job
    that alpha was there for, so it wins.
    """
    stroke = g.get("point_stroke")
    if stroke and stroke != "none":
        return 1.0
    return point_alpha


def _errorbar(ax, x, lo, hi, cap_width, color, lw, zorder=4):
    """Error bar with caps drawn in DATA units, mirroring ggplot2's geom_errorbar.

    matplotlib's `capsize` is in points, so a Python figure and the equivalent R
    figure disagree whenever the axis range or panel width changes. ggplot2 sizes
    the cap as a fraction of the category slot, so it stays proportional. Drawing
    the caps as explicit segments is the only way the two match at every size.
    """
    h = cap_width / 2.0
    out = ax.plot([x, x], [lo, hi], color=color, lw=lw, zorder=zorder,
                  solid_capstyle="butt")
    for yy in (lo, hi):
        out += ax.plot([x - h, x + h], [yy, yy], color=color, lw=lw,
                       zorder=zorder, solid_capstyle="butt")
    return out


def _mean_crossbar(ax, x, m, width, color, lw, zorder=4):
    """The mean line: geom_crossbar's box collapsed to zero height."""
    return ax.plot([x - width / 2, x + width / 2], [m, m], color=color, lw=lw,
                   zorder=zorder, solid_capstyle="butt")


def _as_groups(data, order=None):
    """dict[label] -> values, as float arrays with non-finite values dropped.

    Dropping NaN/inf here rather than in each plot function is what keeps a
    missing measurement from silently poisoning an axis limit: an unfiltered
    NaN reaches `set_ylim` and matplotlib raises "Axis limits cannot be NaN or
    Inf", several frames away from the cell that failed to record. ggplot2 drops
    non-finite rows with a message, so this matches R's behaviour as well.
    """
    n_ = np()
    if not hasattr(data, "items"):
        raise TypeError(
            "data must be a dict of {label: values} holding RAW observations, "
            f"got {type(data).__name__}. From a DataFrame: "
            "{k: g[ycol].to_numpy() for k, g in df.groupby(xcol)}")

    keys = list(data) if order is None else list(order)
    missing = [k for k in keys if k not in data]
    if missing:
        raise KeyError(f"order names group(s) not in data: {missing}. "
                       f"Available: {list(data)}")

    groups, dropped = [], 0
    for k in keys:
        v = n_.asarray(data[k], float).ravel()
        good = v[n_.isfinite(v)]
        dropped += v.size - good.size
        groups.append(good)

    if dropped:
        warnings.warn(f"{dropped} non-finite value(s) dropped before plotting.",
                      stacklevel=3)
    empty = [k for k, v in zip(keys, groups) if v.size == 0]
    if empty:
        warnings.warn(f"group(s) {empty} have no finite observations; "
                      "they will be drawn empty.", stacklevel=3)
    return keys, groups


def barplot(ax, data, order=None, points=None, error=None, width=None,
            point_width=None, colors=None, edgecolor=None, point_color=None,
            point_size=None, point_alpha=None, zero_base=True, seed=1,
            tier="pastel", **bar_kw):
    """Bar of the mean with the individual observations drawn on top.

    Pass RAW values -- {'CORR1': [...], 'JLNS16': [...]} -- not means.
    Returns dict(bars=, errorbars=, points=).
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    labels, groups = _as_groups(data, order)
    k = len(labels)
    width = g["bar_width"] if width is None else width
    point_width = g["point_width"] if point_width is None else point_width
    points = g["point_method"] if points is None else points
    error = g["error"] if error is None else error
    point_alpha = g["point_alpha"] if point_alpha is None else point_alpha
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    fills = colors if colors is not None else palette(k, tier=tier)
    edges = edgecolor if edgecolor is not None else tok["colors"]["fg"]
    pcols = point_color if point_color is not None else tok["colors"]["fg"]
    if isinstance(pcols, str):
        pcols = [pcols] * k
    if isinstance(edges, str):
        edges = [edges] * k

    x = n_.arange(k)
    # An all-empty group would make mean() warn and return NaN; _as_groups has
    # already warned about it, so keep it quiet and let the bar be zero-height.
    means = n_.array([v.mean() if v.size else 0.0 for v in groups])
    bars = ax.bar(x, means, width=width, color=fills, edgecolor=edges,
                  linewidth=mpl.rcParams["axes.linewidth"], zorder=1, **bar_kw)

    ebars = None
    errs = None
    if error and error != "none":
        # Caps in DATA units (width * error_width_frac), as ggplot2 does -- not
        # matplotlib's `capsize`, which is in points and so drifts from R
        # whenever the axis range or the panel width changes.
        errs = n_.array([_err(v, error)[1] for v in groups])
        cap_w = width * g["error_width_frac"]
        ebars = []
        for xi, mi, ei in zip(x, means, errs):
            if not n_.isfinite(ei):        # n < 2: spread undefined, draw nothing
                continue
            ebars += _errorbar(ax, xi, mi - ei, mi + ei, cap_w,
                               g["error_colour"],
                               mpl.rcParams["axes.linewidth"], zorder=2)

    pts = []
    for i, (v, pc) in enumerate(zip(groups, pcols)):
        off = point_offsets(v, point_width, points, seed=seed + i)
        pts.append(ax.scatter(x[i] + off, v, s=point_size ** 2, facecolor=pc,
                              edgecolor=g["point_stroke"] or "none",
                              linewidth=mpl.rcParams["axes.linewidth"] * g["point_stroke_width_frac"],
                              alpha=_point_alpha(g, point_alpha), zorder=3))

    ax.set_xticks(x); ax.set_xticklabels(labels)
    ax.set_xlim(-0.5 - width * 0.1, k - 0.5 + width * 0.1)
    if zero_base:
        # Zero must be IN the range, not assumed to be its floor. Hardcoding
        # ylim(0, top) inverted the axis for all-negative data and clipped the
        # negative bars out of sight for mixed-sign data -- both silently.
        finite = [v for v in groups if v.size]
        vals = [0.0] + ([float(n_.concatenate(finite).min()),
                         float(n_.concatenate(finite).max())] if finite else [])
        if errs is not None:
            lo, hi = means - errs, means + errs
            vals += [float(n_.nanmin(lo)), float(n_.nanmax(hi))]
        vals = [v for v in vals if n_.isfinite(v)]
        lo, hi = min(vals), max(vals)
        pad = 0.06 * (hi - lo) if hi > lo else 1.0
        # Pad only away from the baseline, so bars still sit flush on zero.
        ax.set_ylim(lo - (0 if lo == 0 else pad), hi + (0 if hi == 0 else pad))
    return {"bars": bars, "errorbars": ebars, "points": pts}


def dotplot(ax, data, order=None, points=None, error=None, width=None,
            point_width=None, colors=None, point_size=None, point_alpha=None,
            seed=1, tier="deep"):
    """Individual observations with a mean crossbar, no bar.

    Preferable to barplot() whenever the bar adds nothing the points don't
    already show -- which is most of the time for a measured variable.
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    labels, groups = _as_groups(data, order)
    k = len(labels)
    width = g["bar_width"] if width is None else width
    point_width = g["point_width"] if point_width is None else point_width
    points = g["point_method"] if points is None else points
    error = g["error"] if error is None else error
    point_alpha = g["point_alpha"] if point_alpha is None else point_alpha
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    cols = colors if colors is not None else palette(k, tier=tier)
    lw = mpl.rcParams["axes.linewidth"]

    # Geometry mirrors R's ls_dots() exactly, via the shared tokens: the mean
    # crossbar is a fraction of the slot width, not the whole slot, and the mean
    # and error bar take the GROUP colour rather than black.
    cross_w = width * g["crossbar_width_frac"]
    cap_w = cross_w * g["crossbar_error_width_frac"]

    x = n_.arange(k)
    for i, (v, c) in enumerate(zip(groups, cols)):
        off = point_offsets(v, point_width, points, seed=seed + i)
        ax.scatter(x[i] + off, v, s=point_size ** 2, facecolor=c,
                   edgecolor=g["point_stroke"] or "none",
                   linewidth=lw * g["point_stroke_width_frac"], alpha=_point_alpha(g, point_alpha), zorder=3)
        m, e = _err(v, error if error else "se")
        if error and error != "none" and n_.isfinite(e):
            _errorbar(ax, x[i], m - e, m + e, cap_w, g["error_colour"], lw)
        if n_.isfinite(m):
            _mean_crossbar(ax, x[i], m, cross_w, g.get("mean_colour") or c,
                           lw * g["mean_lw_scale"])
    ax.set_xticks(x); ax.set_xticklabels(labels)
    ax.set_xlim(-0.6, k - 0.4)
    return None


_VIOLIN_WARNED = [False]


def _nrd0(v):
    """R's stats::density() default bandwidth (`bw.nrd0`).

    matplotlib's violinplot defaults to Scott's rule, which gives a visibly
    different shape from ggplot2 for the same data. Reimplementing nrd0 is what
    makes an R violin and a Python violin the same picture.
    """
    n_ = np()
    n = v.size
    sd = v.std(ddof=1) if n > 1 else 0.0
    iqr = n_.percentile(v, 75) - n_.percentile(v, 25)
    a = min(sd, iqr / 1.349) if iqr > 0 else sd
    if not a > 0:
        a = sd if sd > 0 else abs(v[0]) if v[0] != 0 else 1.0
    return 0.9 * a * n ** (-0.2)


def _kde(v, trim=True, n_grid=512, cut=3.0):
    n_ = np()
    bw = _nrd0(v)
    lo, hi = (v.min(), v.max()) if trim else (v.min() - cut * bw, v.max() + cut * bw)
    grid = n_.linspace(lo, hi, n_grid)
    z = (grid[:, None] - v[None, :]) / bw
    dens = n_.exp(-0.5 * z ** 2).sum(1) / (v.size * bw * n_.sqrt(2 * n_.pi))
    return grid, dens


def violinplot(ax, data, order=None, points=None, error=None, width=None,
               point_width=None, colors=None, edgecolor=None, point_color=None,
               point_size=None, point_alpha=None, trim=None, scale=None,
               box=True, seed=1, tier="pastel", line_tier="deep", **violin_kw):
    """Violin of the distribution with the individual observations on top.

    Pass RAW values -- {'WT': [...], 'Het': [...]} -- not summaries. The body
    takes the pastel tier and the outline, points, mean and error bars take the
    deep tier, so a violin and its points read as one colour.

    A violin needs enough observations to mean anything: below ~10 per group the
    density is mostly bandwidth, and dotplot() is the honest choice. This
    messages once rather than drawing a confident shape over five points.

    `scale` follows ggplot2's geom_violin, but defaults to "width" (equal
    maximum width) rather than ggplot2's "area", because equal-area violins
    collapse a widely-spread group into a sliver the points then spill out of.
    The usual objection to "width" -- that it hides differing n -- does not
    apply here, since every observation is drawn and n is countable off the
    figure. Use "count" to encode n by area, or "area" for ggplot2's default.

    Returns dict(bodies=, points=).
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    labels, groups = _as_groups(data, order)
    k = len(labels)
    width = g["violin_width"] if width is None else width
    trim = g["violin_trim"] if trim is None else trim
    scale = g.get("violin_scale", "width") if scale is None else scale
    point_width = g["point_width"] if point_width is None else point_width
    points = g.get("violin_points_default", g["point_method"]) if points is None else points
    error = g["error"] if error is None else error
    point_alpha = g["point_alpha"] if point_alpha is None else point_alpha
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    lw = mpl.rcParams["axes.linewidth"]

    fills = colors if colors is not None else palette(k, tier=tier)
    lines = edgecolor if edgecolor is not None else palette(k, tier=line_tier)
    if isinstance(fills, str):
        fills = [fills] * k
    if isinstance(lines, str):
        lines = [lines] * k
    pcols = point_color if point_color is not None else lines
    if isinstance(pcols, str):
        pcols = [pcols] * k

    if not _VIOLIN_WARNED[0] and any(v.size < 10 for v in groups):
        _VIOLIN_WARNED[0] = True
        small = min(v.size for v in groups)
        warnings.warn(
            f"violinplot(): a group has n = {small}. Below ~10 the kernel density "
            "is mostly bandwidth, not data -- dotplot() shows the same "
            "information honestly.", stacklevel=2)

    # A group can be empty once non-finite values are dropped. It keeps its slot
    # and tick label -- the reader should see that the group exists and has no
    # usable data -- but there is no density to draw, and it must not drag the
    # shared scaling to zero for every other violin.
    grids = [_kde(v, trim) if v.size else None for v in groups]
    dens_max = [d.max() for gd in grids if gd is not None for _, d in (gd,)]
    if not dens_max:
        warnings.warn("violinplot(): no group has usable data; nothing drawn.",
                      stacklevel=2)
        ax.set_xticks(n_.arange(k)); ax.set_xticklabels(labels)
        ax.set_xlim(-0.6, k - 0.4)
        return {"bodies": [], "points": []}
    dmax_all = max(dens_max)
    nmax = max((v.size for v in groups if v.size), default=1)

    cross_w = width * g["violin_crossbar_width_frac"]
    cap_w = cross_w * g["crossbar_error_width_frac"]

    x = n_.arange(k)
    bodies, pts = [], []
    for i, (v, gd) in enumerate(zip(groups, grids)):
        if gd is not None:
            grid, dens = gd
            # ggplot2's three scalings, reproduced exactly.
            dpeak = dens.max()
            if scale == "width":
                vw = dens / dpeak if dpeak > 0 else dens
            elif scale == "count":
                vw = dens / dmax_all * (v.size / nmax)
            else:                                # "area"
                vw = dens / dmax_all
            half = vw * width / 2.0
            bodies.append(ax.fill_betweenx(grid, x[i] - half, x[i] + half,
                                           facecolor=fills[i], edgecolor=lines[i],
                                           linewidth=lw, alpha=g["violin_alpha"],
                                           zorder=1, **violin_kw))
        off = point_offsets(v, point_width, points, seed=seed + i)
        pts.append(ax.scatter(x[i] + off, v, s=point_size ** 2, facecolor=pcols[i],
                              edgecolor=g["point_stroke"] or "none",
                              linewidth=lw * g["point_stroke_width_frac"], alpha=_point_alpha(g, point_alpha), zorder=3))
        if box:
            m, e = _err(v, error if error else "se")
            if error and error != "none" and n_.isfinite(e):
                _errorbar(ax, x[i], m - e, m + e, cap_w, g["error_colour"], lw)
            if n_.isfinite(m):
                _mean_crossbar(ax, x[i], m, cross_w,
                               g.get("mean_colour") or lines[i],
                               lw * g["mean_lw_scale"])

    ax.set_xticks(x); ax.set_xticklabels(labels)
    ax.set_xlim(-0.6, k - 0.4)
    return {"bodies": bodies, "points": pts}


def boxplot(ax, data, order=None, points=None, width=None,
            point_width=None, colors=None, edgecolor=None, point_color=None,
            point_size=None, point_alpha=None, mean=None, seed=1,
            tier="pastel", line_tier="deep", **box_kw):
    """Box (median + quartiles) with the individual observations drawn on top.

    The mid-n companion to violinplot() (needs n >= ~10) and dotplot().
    The box shows median and quartiles natively; an optional mean crossbar
    (token `geom.box_mean`, default True) adds the mean for direct comparison
    with the dot/violin panels -- median vs mean offset reads as skew.
    Pass RAW values -- {'WT': [...], ...} -- not summaries.
    Outliers are hidden (showfliers=False) because every observation is drawn
    explicitly on top; drawing both double-counts extremes.

    Returns dict(boxes=, points=).
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    labels, groups = _as_groups(data, order)
    k = len(labels)
    width = g["box_width"] if width is None else width
    point_width = g["point_width"] if point_width is None else point_width
    points = g.get("box_points_default", g["point_method"]) if points is None else points
    point_alpha = g["point_alpha"] if point_alpha is None else point_alpha
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    mean = g.get("box_mean", True) if mean is None else mean
    lw = mpl.rcParams["axes.linewidth"]

    fills = colors if colors is not None else palette(k, tier=tier)
    lines = edgecolor if edgecolor is not None else palette(k, tier=line_tier)
    if isinstance(fills, str):
        fills = [fills] * k
    if isinstance(lines, str):
        lines = [lines] * k
    pcols = point_color if point_color is not None else lines
    if isinstance(pcols, str):
        pcols = [pcols] * k

    x = n_.arange(k)
    # Per-group colours: matplotlib's boxplot takes one style for all boxes,
    # so paint each box/median/whisker/cap afterwards to match R's mapped aes.
    res = ax.boxplot([v for v in groups], positions=x, widths=width,
                     patch_artist=True, showfliers=False,
                     medianprops=dict(color="black", linewidth=lw),
                     boxprops=dict(linewidth=lw),
                     whiskerprops=dict(linewidth=lw),
                     capprops=dict(linewidth=lw),
                     **box_kw)
    for i, b in enumerate(res["boxes"]):
        b.set(facecolor=fills[i], edgecolor=lines[i],
              alpha=g.get("box_alpha", 1.0))
    for i, m in enumerate(res["medians"]):
        m.set_color(lines[i])
    # Whiskers/caps come in pairs per box; map each pair to its group colour,
    # matching R where every boxplot element takes the mapped colour aes.
    wi = 0
    for i in range(k):
        for _ in range(2):
            if wi < len(res["whiskers"]):
                res["whiskers"][wi].set_color(lines[i])
                wi += 1
    ci = 0
    for i in range(k):
        for _ in range(2):
            if ci < len(res["caps"]):
                res["caps"][ci].set_color(lines[i])
                ci += 1

    pts = []
    for i, (v, pc) in enumerate(zip(groups, pcols)):
        off = point_offsets(v, point_width, points, seed=seed + i)
        pts.append(ax.scatter(x[i] + off, v, s=point_size ** 2, facecolor=pc,
                              edgecolor=g["point_stroke"] or "none",
                              linewidth=lw * g["point_stroke_width_frac"],
                              alpha=_point_alpha(g, point_alpha), zorder=3))
    if mean:
        cross_w = width * g["crossbar_width_frac"]
        for i, (v, c) in enumerate(zip(groups, lines)):
            m, _ = _err(v, "se")
            if n_.isfinite(m):
                _mean_crossbar(ax, x[i], m, cross_w,
                               g.get("mean_colour") or c,
                               lw * g["mean_lw_scale"])
    ax.set_xticks(x); ax.set_xticklabels(labels)
    ax.set_xlim(-0.6, k - 0.4)
    return {"boxes": res["boxes"], "points": pts}


def traceplot(ax, x, Y, color=None, band_color=None, error=None, alpha=None,
              label=None, line_kw=None, ribbon_kw=None):
    """Mean trace with an error ribbon (time series: AP, CaT, FPD).

    x: (n_time,) time base. Y: (n_rep, n_time) replicates, NaN-tolerant --
    the mean and error are computed per time point over finite values, so
    uneven sampling across replicates is fine.
    The band is `band_color` (default: the line colour) at
    `geom.ribbon_alpha` (0.25) -- pass the pastel tier to match R's
    pastel-body / deep-outline convention when the line takes the deep tier.
    Overlapping groups stay readable without an explicit draw order.

    Returns dict(line=, ribbon=).
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    error = g.get("ribbon_error", g["error"]) if error is None else error
    alpha = g.get("ribbon_alpha", 0.25) if alpha is None else alpha
    x = n_.asarray(x, float)
    Y = n_.asarray(Y, float)
    if Y.ndim == 1:
        Y = Y[None, :]
    color = color or tok["colors"]["fg"]
    band_color = band_color or color
    lw = mpl.rcParams["axes.linewidth"]
    glw = mpl.rcParams["lines.linewidth"]

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", category=RuntimeWarning)
        mean = n_.nanmean(Y, axis=0)
        n = n_.isfinite(Y).sum(axis=0)
        sd = n_.nanstd(Y, axis=0, ddof=1)
    se = sd / n_.sqrt(n_.maximum(n, 1))
    if error == "sd":
        half = sd
    elif error == "ci":
        half = 1.96 * se
    elif error in (None, "none"):
        half = None
    else:
        half = se

    line = ax.plot(x, mean, color=color, lw=glw, label=label,
                   **(line_kw or {}))[0]
    ribbon = None
    if half is not None:
        valid = n_.isfinite(mean) & n_.isfinite(half)
        ribbon = ax.fill_between(x[valid], (mean - half)[valid],
                                 (mean + half)[valid],
                                 color=band_color, alpha=alpha, linewidth=0,
                                 **(ribbon_kw or {}))
    # Keep line on top of its own band.
    line.set_zorder(line.get_zorder() + 1)
    return {"line": line, "ribbon": ribbon}


def legend_outside(ax, **kwargs):
    """Place the legend outside right, matching ggplot2's legend.position.

    There is no rcParam for this in matplotlib -- ax.legend() defaults to
    inside -- so call explicitly on Python figures with a legend. Mirrors the
    R default (legend.position = "right") without per-figure magic numbers.
    """
    kw = dict(loc="center left", bbox_to_anchor=(1.02, 0.5), frameon=False)
    kw.update(kwargs)
    return ax.legend(**kw)


def pairedplot(ax, data, order=None, points=None, error=None, width=None,
               point_width=None, colors=None, point_size=None,
               point_alpha=None, mean=True, seed=1, tier="deep"):
    """Paired before-after plot: one line per subject plus group summaries.

    The daily drug-wash-in figure: each subject (cell, animal) is a thin muted
    line from condition 1 to condition 2, and each condition gets the same mean
    crossbar + error bar as dotplot(). Subject lines use
    `geom.paired_line_colour` at `geom.paired_line_alpha` -- not the group
    colours, so the direction of change reads first. With more than two
    conditions the lines become spaghetti; facet or use dotplot().

    data: dict of exactly 2 {condition: values} holding RAW observations,
    paired by index (values[i] is the same subject in both). Unequal lengths
    raise -- silently recycling or truncating pairs would fabricate subjects.
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    labels, groups = _as_groups(data, order)
    if len(labels) != 2:
        raise ValueError(
            f"pairedplot() needs exactly 2 conditions, got {len(labels)} "
            f"({list(labels)}). For 3+ groups use dotplot().")
    if len(groups[0]) != len(groups[1]):
        raise ValueError(
            f"pairedplot() needs equal n per condition (pairs), got "
            f"{len(groups[0])} vs {len(groups[1])}. Unpaired data belong in "
            f"dotplot().")
    k = 2
    width = g["bar_width"] if width is None else width
    point_width = g["point_width"] if point_width is None else point_width
    points = "none" if points is None else points
    error = g["error"] if error is None else error
    point_alpha = g["point_alpha"] if point_alpha is None else point_alpha
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    cols = colors if colors is not None else palette(k, tier=tier)
    lw = mpl.rcParams["axes.linewidth"]

    cross_w = width * g["crossbar_width_frac"]
    cap_w = cross_w * g["crossbar_error_width_frac"]

    x = n_.arange(k)
    plines = []
    for s in range(len(groups[0])):
        plines += ax.plot(x, [groups[0][s], groups[1][s]],
                          color=g["paired_line_colour"],
                          alpha=g["paired_line_alpha"], lw=lw, zorder=2,
                          solid_capstyle="butt")
    pts = []
    for i, (v, c) in enumerate(zip(groups, cols)):
        if points != "none":
            off = point_offsets(v, point_width, points, seed=seed + i)
            pts.append(ax.scatter(x[i] + off, v, s=point_size ** 2,
                                  facecolor=c,
                                  edgecolor=g["point_stroke"] or "none",
                                  linewidth=lw * g["point_stroke_width_frac"],
                                  alpha=_point_alpha(g, point_alpha), zorder=3))
        m, e = _err(v, error if error else "se")
        if error and error != "none" and n_.isfinite(e):
            _errorbar(ax, x[i], m - e, m + e, cap_w, g["error_colour"], lw)
        if mean and n_.isfinite(m):
            _mean_crossbar(ax, x[i], m, cross_w, g.get("mean_colour") or c,
                           lw * g["mean_lw_scale"])
    ax.set_xticks(x); ax.set_xticklabels(labels)
    ax.set_xlim(-0.6, k - 0.4)
    return {"pairs": plines, "points": pts}


def dose_zero(doses):
    """Placement for a zero dose on a log axis.

    log10(0) is -inf, so a vehicle/zero-dose group cannot sit on a log axis at
    its true value. The convention is one decade below the lowest nonzero dose.
    Returns that value; relocate explicitly so the shift is visible in the
    code. Mirrors R's ls_dose_zero().
    """
    n_ = np()
    d = n_.asarray(list(doses) if isinstance(doses, dict) else doses, float)
    pos = d[n_.isfinite(d) & (d > 0)]
    if pos.size == 0:
        raise ValueError("dose_zero(): no positive doses to place zero against.")
    return float(pos.min() / 10)


def dose_cap(doses):
    """Error-bar cap width for a dose-response plot, in x data units.

    Categorical plots size caps from the slot width, but doses live on a
    continuous axis with no slots. The cap is `geom.error_width_frac` (0.3) of
    the median spacing between dose levels. Both languages compute it
    identically, so parity holds by construction. Mirrors R's ls_dose_cap().
    """
    n_ = np()
    u = n_.unique(n_.asarray(list(doses) if isinstance(doses, dict) else doses,
                             float))
    u = u[n_.isfinite(u)]
    if u.size < 2:
        raise ValueError("dose_cap(): need at least two distinct dose levels.")
    return float(n_.median(n_.diff(u))) * tokens()["geom"]["error_width_frac"]


def doseplot(ax, doses, values=None, error=None, cap_width=None, zero=None,
             logx=True, point_size=None, color=None, seed=1):
    """Dose-response summary: mean point + error bar per dose, connected.

    doses: dict {dose: [replicates]} (like the rest of the family) or, with
    values=, two parallel arrays (dose per observation, response per
    observation). Pass RAW replicates, not means.
    zero: relocated position for dose 0 (see dose_zero()); pass
    dose_zero(doses) when a vehicle group is present -- dose 0 cannot sit on a
    log axis at its true value and silently dropping it is worse than moving it.
    With logx=False the axis stays linear and zero needs no relocation.
    Caps are sized by dose_cap() unless cap_width is given (units vary, so an
    explicit width beats a guessed one -- mirrors R's required err_width).

    Returns dict(points=, line=).
    """
    n_ = np()
    tok = tokens(); g = tok["geom"]
    if values is None:
        if not hasattr(doses, "items"):
            raise TypeError(
                "doseplot() takes {dose: [replicates]} or (doses, values) "
                "parallel arrays.")
        levels = sorted(doses)
        groups = [n_.asarray(doses[d], float).ravel() for d in levels]
    else:
        doses, values = n_.asarray(doses, float), n_.asarray(values, float)
        levels = sorted(set(doses[n_.isfinite(doses)].tolist()))
        groups = [values[doses == d] for d in levels]
    levels = [float(d) for d in levels]
    if zero is not None:
        levels = [zero if d == 0 else d for d in levels]
    elif any(d == 0 for d in levels) and logx:
        raise ValueError(
            "doseplot(): dose 0 cannot sit on a log axis. Pass "
            "zero=dose_zero(doses) (vehicle convention: a decade below the "
            "lowest nonzero dose) or logx=False.")
    error = g["error"] if error is None else error
    point_size = mpl.rcParams["lines.markersize"] if point_size is None else point_size
    color = color or tok["colors"]["fg"]
    lw = mpl.rcParams["axes.linewidth"]
    glw = mpl.rcParams["lines.linewidth"]
    if cap_width is None:
        cap_width = float(n_.median(n_.diff(sorted(levels)))) * g["error_width_frac"]

    xs = n_.array(levels)
    means = n_.array([v[n_.isfinite(v)].mean() if n_.isfinite(v).any()
                      else n_.nan for v in groups])
    pts = ax.scatter(xs, means, s=point_size ** 2, facecolor=color,
                     edgecolor=g["point_stroke"] or "none",
                     linewidth=lw * g["point_stroke_width_frac"],
                     alpha=_point_alpha(g, g["point_alpha"]), zorder=3)
    for xi, v in zip(xs, groups):
        _, e = _err(v, error if error else "se")
        m = float(v[n_.isfinite(v)].mean()) if n_.isfinite(v).any() else n_.nan
        if error and error != "none" and n_.isfinite(e):
            _errorbar(ax, xi, m - e, m + e, cap_width, g["error_colour"], lw)
    line = ax.plot(xs, means, color=color, lw=glw, zorder=2,
                   solid_capstyle="butt")[0]
    if logx:
        ax.set_xscale("log")
    return {"points": pts, "line": line}


def continuous(name=None, lut=None):
    """Continuous colormap name honouring the tokens (default viridis).

    Mirrors R's scale_*_ls_c: pass the result as cmap= to imshow/pcolormesh/
    scatter. `name` overrides tokens["palette"]["sequential_py"].
    """
    tok = tokens()
    cmap = name or tok["palette"].get("sequential_py", "viridis")
    if lut is not None:
        import matplotlib.pyplot as plt
        return plt.get_cmap(cmap, lut)
    return cmap


def diverging(name=None, lut=None):
    """Diverging colormap name honouring the tokens (default RdBu_r).

    Mirrors R's scale_fill_ls_div. Note the _r suffix is deliberate: R's
    RColorBrewer "RdBu" and matplotlib's "RdBu_r" run in the same direction.
    """
    tok = tokens()
    cmap = name or tok["palette"].get("diverging_py", "RdBu_r")
    if lut is not None:
        import matplotlib.pyplot as plt
        return plt.get_cmap(cmap, lut)
    return cmap


# --------------------------------------------------------------------------- #
# style-file export (for pipelines that can't import Python)
# --------------------------------------------------------------------------- #

def _fmt(v) -> str:
    if isinstance(v, bool):
        return str(v)
    if isinstance(v, (list, tuple)):
        return ", ".join(_fmt(x) for x in v)
    if isinstance(v, str) and v.startswith("#"):
        return v[1:]                      # '#' starts a comment in rc files
    return str(v)


def style_text(context: str | None = None, **kwargs) -> str:
    p = dict(rc(context, **kwargs))
    cyc = p.pop("axes.prop_cycle", None)
    lines = [f"# LS theme -- context: {_ctx(context)['name']} -- generated by ls_theme.py",
             "# Do not edit by hand; edit ls_tokens.json and regenerate.", ""]
    for k in sorted(p):
        lines.append(f"{k}: {_fmt(p[k])}")
    if cyc is not None:
        cols = ", ".join(f"'{c.lstrip('#')}'" for c in cyc.by_key()["color"])
        lines.append(f"axes.prop_cycle: cycler('color', [{cols}])")
    return "\n".join(lines) + "\n"


def write_style(outdir=".", context: str | None = None, name=None, **kwargs) -> Path:
    """Write ls-<context>.mplstyle -> use with plt.style.use(path)."""
    c = _ctx(context)["name"]
    p = Path(outdir) / (name or f"ls-{c}.mplstyle")
    p.write_text(style_text(context, **kwargs))
    return p.resolve()


def write_matplotlibrc(outdir=".", context: str | None = None, **kwargs) -> Path:
    """Write ./matplotlibrc -- matplotlib auto-loads it from the working
    directory, so scripts get the theme without importing anything."""
    p = Path(outdir) / "matplotlibrc"
    p.write_text(style_text(context, **kwargs))
    return p.resolve()


# --------------------------------------------------------------------------- #
# demo
# --------------------------------------------------------------------------- #

def demo(path="ls_demo_python.png", context: str | None = None, width_mm="double"):
    import numpy as np
    import matplotlib.pyplot as plt

    rng = np.random.default_rng(7)
    with theme(context):
        fig, axes = plt.subplots(2, 2, figsize=figsize(width_mm, aspect=0.62))

        # A -- bar + points, semantic two-group colouring
        ax = axes[0, 0]
        d = {"CORR1": rng.normal(340, 22, 10), "JLNS16": rng.normal(392, 38, 10)}
        barplot(ax, d,
                colors=[col("control", tier="fill"), col("case", tier="fill")],
                point_color=[col("control"), col("case")])
        ax.set(ylabel="FPD$_c$ (ms)", title="Two groups")
        panel_label(ax, "A")

        # B -- bar + points, pastel fills from the palette
        ax = axes[0, 1]
        d = {f"{r} Hz": rng.normal(m, s, 9) for r, m, s in
             [(1, 1.0, .09), (2, .74, .08), (3, .44, .10), (4, .31, .07)]}
        barplot(ax, d)
        ax.set(ylabel="Contraction amp. (norm.)", title="Rate dependence")
        panel_label(ax, "B")

        # C -- dot plot: same information, no bar
        ax = axes[1, 0]
        d = {"WT": rng.normal(310, 20, 14), "Het": rng.normal(355, 30, 14),
             "Hom": rng.normal(410, 45, 14)}
        dotplot(ax, d)
        ax.set(ylabel="APD$_{90}$ (ms)", title="Dot plot")
        panel_label(ax, "C")

        # D -- deep tier for lines
        ax = axes[1, 1]
        x = np.linspace(0, 10, 200)
        for i, lab in enumerate(tokens()["palette"]["names"][:5]):
            ax.plot(x, np.sin(x) + 0.35 * i, label=lab)
        ax.legend(ncol=2, loc="upper right")
        ax.set(xlabel="Time (s)", ylabel="Signal (a.u.)", title="Line series")
        panel_label(ax, "D")

        out = save(fig, path)
        plt.close(fig)
    return out


if __name__ == "__main__":
    import argparse

    ap = argparse.ArgumentParser(description="LS theme utilities")
    ap.add_argument("--context", default=None)
    ap.add_argument("--write-style", metavar="DIR")
    ap.add_argument("--write-rc", metavar="DIR")
    ap.add_argument("--demo", metavar="PATH", nargs="?", const="ls_demo_python.png")
    a = ap.parse_args()

    if a.write_style:
        print("wrote", write_style(a.write_style, a.context))
    if a.write_rc:
        print("wrote", write_matplotlibrc(a.write_rc, a.context))
    if a.demo:
        print("wrote", demo(a.demo, a.context))
    if not (a.write_style or a.write_rc or a.demo):
        ap.print_help()
