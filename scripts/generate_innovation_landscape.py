import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch
import matplotlib as mpl
import os
import textwrap

# -----------------------------
# Board-report Figure 2 generator
# The innovation landscape: Status quo -> Missing link -> VIG solution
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

    # Title with text wrapping
    title_width = int(len(title) * 0.5)  # wrap at roughly half current length
    wrapped_title = textwrap.fill(title, width=title_width)
    
    title_y = y + h - 0.12*h
    ax.text(
        x + 0.05*w, title_y, wrapped_title,
        ha="left", va="top",
        fontsize=16, fontweight="bold", color=title_color,
        wrap=True
    )

    # Bullets with text wrapping
    wrapped_bullets = []
    for b in bullets:
        wrapped = textwrap.fill(b, width=20)
        wrapped_bullets.append(wrapped)
    
    bullet_text = "\n".join([f"• {b}" for b in wrapped_bullets])
    ax.text(
        x + 0.05*w, y + h - 0.40*h, bullet_text,
        ha="left", va="top",
        fontsize=14, color=text_color, linespacing=1.4
    )

def add_down_arrow(ax, x, y_top, y_bottom, color=DARK, lw=2.2):
    """Add a larger down arrow connecting upper and lower sections."""
    arr = FancyArrowPatch(
        (x, y_top), (x, y_bottom),
        arrowstyle="-|>", mutation_scale=20,
        linewidth=lw, color=color,
        shrinkA=8, shrinkB=8
    )
    ax.add_patch(arr)

def build_figure(save_path_base="innovation_landscape", fmt="png"):
    """Build and save the innovation landscape figure.
    
    Parameters:
    -----------
    save_path_base : str
        Base filename without extension
    fmt : str
        Output format: 'png', 'pdf', 'svg', or comma-separated list (default: 'png')
    """
    # Ensure img directory exists
    dir_img = "../img"
    os.makedirs(dir_img, exist_ok=True)
    
    # Parse format string
    formats = [f.strip() for f in fmt.split(",")]
    
    fig = plt.figure(figsize=(16, 9), dpi=200)
    ax = plt.gca()
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.axis("off")
    fig.patch.set_facecolor(WHITE)

    # Title (board-report style: compact, confident)
    ax.text(0.5, 0.96, "The Innovation Landscape",
            fontsize=28, fontweight="bold", color=DARK, ha="center", va="top")
    ax.text(0.5, 0.88, "From industry status quo through the missing link to VIG's climate-adjusted solution",
            fontsize=17, color=DARK, ha="center", va="top", alpha=0.9)

    # ========== THREE COLUMNS ==========
    y_col = 0.12
    h_col = 0.65
    col_width = 0.28
    gap_col = 0.02
    
    # Calculate column positions (centered layout)
    total_width = 3 * col_width + 2 * gap_col
    x_start = (1 - total_width) / 2
    
    x_left = x_start
    x_middle = x_left + col_width + gap_col
    x_right = x_middle + col_width + gap_col

    # LEFT COLUMN: Industry Status Quo
    add_block(
        ax, x_left, y_col, col_width, h_col,
        title="Industry Status Quo\nNatCat & Material Damages",
        bullets=[
            "Mature models",
            "Widely adopted across insurers"
        ],
        facecolor=LIGHT,
        edgecolor=DARK,
        title_color=DARK,
        text_color=DARK,
        lw=1.6,
        rounding=0.02
    )

    # MIDDLE COLUMN: The Missing Link
    add_block(
        ax, x_middle, y_col, col_width, h_col,
        title="The Missing Link\nPhysical Climate Risk",
        bullets=[
            "Personal insurance (Life & Health)",
            "Long-duration liabilities",
            "Historically qualitative treatment"
        ],
        facecolor="#FFF9E6",  # subtle yellow highlight
        edgecolor=DARK,
        title_color=DARK,
        text_color=DARK,
        lw=1.6,
        rounding=0.02
    )

    # Arrow between middle and right columns
    arrow_x_mid = x_middle + col_width + 0.5 * gap_col
    arrow_y_top = y_col + h_col * 0.5 + 0.05
    arrow_y_bottom = y_col + h_col * 0.5 - 0.05
    add_down_arrow(ax, arrow_x_mid, arrow_y_top, arrow_y_bottom, color=LIME, lw=2.5)

    # RIGHT COLUMN: VIG's Innovation
    add_block(
        ax, x_right, y_col, col_width, h_col,
        title="VIG's Innovation\nClimate-Adjusted Life Tables",
        bullets=[
            "Quantified financial impact",
            "Interactive dashboard",
            "Academic leadership (CCI 26)",
            "Transparent, auditable"
        ],
        facecolor=DARK,
        edgecolor=LIME,
        title_color=LIME,
        text_color=LIME,
        lw=2.0,
        rounding=0.02
    )

    # Save in requested formats
    saved_files = []
    for f in formats:
        if f not in ["png", "pdf", "svg"]:
            print(f"Warning: Unknown format '{f}', skipping.")
            continue
        filepath = os.path.join(dir_img, f"{save_path_base}.{f}")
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
