import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch
import matplotlib as mpl
import os

# -----------------------------
# Board-report Figure 1 generator
# -----------------------------
# Brand colors (from your spec)
DARK = "#000024"    # science dark
LIME = "#D8FFA5"    # accent
LIGHT = "#EFEFEF"   # light gray
WHITE = "#FFFFFF"

# Try to use Montserrat (falls back gracefully if not installed)
mpl.rcParams["font.family"] = "Montserrat"
mpl.rcParams["pdf.fonttype"] = 42   # embed TrueType where possible
mpl.rcParams["ps.fonttype"]  = 42

def add_block(ax, x, y, w, h, title, bullets,
              facecolor=LIGHT, edgecolor=DARK, title_color=DARK, text_color=DARK,
              lw=1.6, rounding=0.02):
    """Add a rounded rectangle block with a title and bullet list."""
    box = FancyBboxPatch(
        (x, y), w, h,
        boxstyle=f"round,pad=0.012,rounding_size={rounding}",
        linewidth=lw,
        edgecolor=edgecolor,
        facecolor=facecolor
    )
    ax.add_patch(box)

    # Title
    ax.text(
        x + 0.03*w, y + h - 0.18*h, title,
        ha="left", va="top",
        fontsize=12.5, fontweight="bold", color=title_color
    )

    # Bullets (tight)
    bullet_text = "\n".join([f"• {b}" for b in bullets])
    ax.text(
        x + 0.03*w, y + h - 0.47*h, bullet_text,
        ha="left", va="top",
        fontsize=10.5, color=text_color, linespacing=1.25
    )

def add_arrow(ax, x0, y0, x1, y1, color=DARK, lw=1.6):
    """Add a clean arrow between blocks."""
    arr = FancyArrowPatch(
        (x0, y0), (x1, y1),
        arrowstyle="-|>", mutation_scale=14,
        linewidth=lw, color=color,
        shrinkA=6, shrinkB=6
    )
    ax.add_patch(arr)

def add_status_strip(ax, x, y, w, h, left_title, left_lines, right_title, right_lines):
    """Bottom comparison strip: P&C vs Life & Health."""
    strip = FancyBboxPatch(
        (x, y), w, h,
        boxstyle="round,pad=0.012,rounding_size=0.02",
        linewidth=1.6, edgecolor=DARK, facecolor=WHITE
    )
    ax.add_patch(strip)

    # vertical divider
    ax.plot([x + w/2, x + w/2], [y + 0.08*h, y + 0.92*h], color=DARK, lw=1.2)

    # titles
    ax.text(x + 0.03*w, y + 0.82*h, left_title, ha="left", va="top",
            fontsize=11.5, fontweight="bold", color=DARK)
    ax.text(x + 0.53*w, y + 0.82*h, right_title, ha="left", va="top",
            fontsize=11.5, fontweight="bold", color=DARK)

    # content
    ax.text(x + 0.03*w, y + 0.64*h, "\n".join([f"• {t}" for t in left_lines]),
            ha="left", va="top", fontsize=10.2, color=DARK, linespacing=1.25)
    ax.text(x + 0.53*w, y + 0.64*h, "\n".join([f"• {t}" for t in right_lines]),
            ha="left", va="top", fontsize=10.2, color=DARK, linespacing=1.25)

    # "VIG closes the gap" tag
    tag_w = 0.22*w
    tag_h = 0.34*h
    tag_x = x + w - tag_w - 0.02*w
    tag_y = y + 0.12*h
    tag = FancyBboxPatch(
        (tag_x, tag_y), tag_w, tag_h,
        boxstyle="round,pad=0.01,rounding_size=0.02",
        linewidth=0, facecolor=LIME
    )
    ax.add_patch(tag)
    ax.text(tag_x + 0.06*tag_w, tag_y + 0.62*tag_h, "VIG closes\nthis gap",
            ha="left", va="center", fontsize=10.7, fontweight="bold", color=DARK)

def build_figure(save_path_base="climate_to_liabilities", fmt="png"):
    """Build and save the climate-to-liabilities figure.
    
    Parameters:
    -----------
    save_path_base : str
        Base filename without extension
    fmt : str
        Output format: 'png', 'pdf', 'svg', or comma-separated list (default: 'png')
    """
    # Ensure img directory exists
    img_dir = "../img"
    os.makedirs(img_dir, exist_ok=True)
    
    # Parse format string
    formats = [f.strip() for f in fmt.split(",")]
    
    fig = plt.figure(figsize=(16, 7), dpi=200)
    ax = plt.gca()
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.axis("off")
    fig.patch.set_facecolor(WHITE)

    # Title (board-report style: compact, confident)
    ax.text(0.03, 0.94, "From Physical Climate Risk to Life Insurance Liabilities",
            fontsize=18, fontweight="bold", color=DARK, ha="left", va="top")
    ax.text(0.03, 0.895, "A transparent, auditable translation layer from climate pathways to balance-sheet metrics",
            fontsize=11.5, color=DARK, ha="left", va="top", alpha=0.9)

    # Block geometry
    y = 0.52
    h = 0.30
    gap = 0.018
    w = (0.94 - 4*gap) / 5
    x0 = 0.03

    # Block colors (science → actuarial → financial)
    colors = [LIGHT, LIGHT, LIGHT, "#F7F7F7", DARK]  # last block dark for endpoint emphasis
    title_colors = [DARK, DARK, DARK, DARK, LIGHT]
    text_colors  = [DARK, DARK, DARK, DARK, LIGHT]
    edge_colors  = [DARK, DARK, DARK, DARK, DARK]

    blocks = [
        ("Climate Pathways\n(SSP / NGFS)",
         ["Emissions scenarios", "Temperature projections", "Policy trajectories"]),
        ("Temperature\nDistribution Shift",
         ["More heat extremes", "Fewer cold days", "Seasonal patterns change"]),
        ("Age-Specific\nMortality Adjustment",
         ["Heat & cold effects", "Adaptation assumptions"]),
        ("Climate-Adjusted\nLife Tables",
         ["Multiplicative adjustment", "Actuarial basis preserved", "Fully auditable"]),
        ("Financial Translation",
         ["EPV (life & annuities)", "Technical provisions", "Solvency / ORSA metrics"])
    ]

    # Draw blocks and arrows
    xs = []
    for i, (title, bullets) in enumerate(blocks):
        x = x0 + i*(w + gap)
        xs.append(x)
        add_block(
            ax, x, y, w, h,
            title, bullets,
            facecolor=colors[i],
            edgecolor=edge_colors[i],
            title_color=title_colors[i],
            text_color=text_colors[i],
            lw=1.7,
            rounding=0.02
        )

    # Arrows (centerline)
    cy = y + h/2
    for i in range(4):
        add_arrow(
            ax,
            xs[i] + w, cy,
            xs[i+1], cy,
            color=DARK, lw=1.6
        )

    # Add small tags under the final block (two rows)
    tag_x_start = xs[-1]
    tag_gap = 0.008
    tag_h = 0.042
    tag_row_gap = 0.006  # vertical gap between rows
    
    # First row: Quantifiable and Auditable
    tag_y_top = y - 0.055
    tag_w_top = (w - tag_gap) / 2  # two tags in first row
    tags_top = ["Quantifiable", "Auditable"]
    for j, t in enumerate(tags_top):
        tx = tag_x_start + j*(tag_w_top + tag_gap)
        tag = FancyBboxPatch(
            (tx, tag_y_top), tag_w_top, tag_h,
            boxstyle="round,pad=0.006,rounding_size=0.015",
            linewidth=1.2, edgecolor=DARK, facecolor=LIME
        )
        ax.add_patch(tag)
        ax.text(tx + 0.5*tag_w_top, tag_y_top + 0.5*tag_h, t,
                ha="center", va="center", fontsize=9.8, fontweight="bold", color=DARK)
    
    # Second row: Scenario-based (centered)
    tag_y_bottom = tag_y_top - tag_h - tag_row_gap
    tag_w_bottom = (w - tag_gap) / 1.6  # slightly wider than top row tags
    tx_center = tag_x_start + (w - tag_w_bottom) / 2
    tag = FancyBboxPatch(
        (tx_center, tag_y_bottom), tag_w_bottom, tag_h,
        boxstyle="round,pad=0.006,rounding_size=0.015",
        linewidth=1.2, edgecolor=DARK, facecolor=LIME
    )
    ax.add_patch(tag)
    ax.text(tx_center + 0.5*tag_w_bottom, tag_y_bottom + 0.5*tag_h, "Scenario-based",
            ha="center", va="center", fontsize=9.8, fontweight="bold", color=DARK)

    # Bottom comparison strip
    add_status_strip(
        ax, 0.03, 0.16, 0.94, 0.22,
        left_title="Industry status quo: Property & Casualty",
        left_lines=["Cat models mature", "Capital integrated", "Widely adopted across insurers"],
        right_title="Industry status quo: Life & Health",
        right_lines=["Historically qualitative", "Hard to stress-test", "Limited audit trail in ORSA"]
    )

    # Footer note
    ax.text(0.03, 0.06,
            "Note: The framework augments (does not replace) existing mortality projection bases via a modular adjustment layer.",
            fontsize=9.8, color=DARK, ha="left", va="center", alpha=0.85)

    # Save in requested formats
    saved_files = []
    for f in formats:
        if f not in ["png", "pdf", "svg"]:
            print(f"Warning: Unknown format '{f}', skipping.")
            continue
        filepath = os.path.join(img_dir, f"{save_path_base}.{f}")
        fig.savefig(filepath, bbox_inches="tight", dpi=200 if f == "png" else 100)
        saved_files.append(filepath)
    plt.close(fig)

    if saved_files:
        print(f"Saved: {', '.join(saved_files)}")
    else:
        print("No files saved.")

if __name__ == "__main__":
    import sys
    fmt = sys.argv[1] if len(sys.argv) > 1 else "png"
    build_figure(fmt=fmt)
