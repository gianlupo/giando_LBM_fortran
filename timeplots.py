#!/usr/bin/env python3
"""
timeplots.py

Reads all `.time` files from ./data with format:

    iteration, time, value

and generates plots of value vs time, saving PNG files into ./post.

All output PNGs are forced to have the same pixel size.

Example input line formats supported:
    0 0.0 1.23
    0,0.0,1.23
    0    0.0    1.23

Usage:
    python timeplots.py
"""

from pathlib import Path
import numpy as np
import matplotlib.pyplot as plt


DATA_DIR = Path("./data")
POST_DIR = Path("./post")

POST_DIR.mkdir(parents=True, exist_ok=True)

# -------------------------------------------------------------------
# Fixed output image size (same for every PNG)
# -------------------------------------------------------------------
WIDTH_PX = 1600
HEIGHT_PX = 900
DPI = 100

FIGSIZE = (WIDTH_PX / DPI, HEIGHT_PX / DPI)


def load_time_file(filepath):
    """
    Load a .time file with columns:
        iteration, time, value
    """
    try:
        data = np.genfromtxt(filepath, delimiter=",")
        if data.ndim == 1 or np.isnan(data).all():
            raise ValueError
    except Exception:
        # fallback: whitespace-separated
        data = np.genfromtxt(filepath)

    if data.ndim == 1:
        data = data.reshape(1, -1)

    if data.shape[1] < 3:
        raise ValueError(f"{filepath} does not contain 3 columns")

    iteration = data[:, 0]
    time = data[:, 1]
    value = data[:, 2]

    return iteration, time, value


def plot_time_series(filepath):
    """
    Generate and save plot for a single .time file.
    """
    _, time, value = load_time_file(filepath)

    slope = (value[1]-value[0])/(time[1]-time[0])

    fig, ax = plt.subplots(figsize=FIGSIZE, dpi=DPI)

    ax.plot(time, value, linewidth=1.5)
    ax.plot([0.,-value[0]/slope],[value[0],0.], '--k', alpha=0.25, linewidth=1.5)
    print(slope,-value[0]/slope)

    ax.set_xlabel("Time")
    ax.set_ylabel("Value")
    ax.set_title(filepath.stem)

    output_path = POST_DIR / f"{filepath.stem}.png"

    fig.tight_layout()

    # Force exact pixel dimensions
    fig.savefig(
        output_path,
        dpi=DPI,
        bbox_inches=None,
        pad_inches=0,
    )

    plt.close(fig)

    print(f"Saved: {output_path} ({WIDTH_PX}x{HEIGHT_PX}px)")


def main():
    files = sorted(DATA_DIR.glob("*.time"))

    if not files:
        print(f"No .time files found in {DATA_DIR}")
        return

    for filepath in files:
        try:
            plot_time_series(filepath)
        except Exception as e:
            print(f"Error processing {filepath}: {e}")


if __name__ == "__main__":
    main()
