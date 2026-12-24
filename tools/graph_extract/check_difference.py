
import cv2
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

from pathlib import Path


# ============================================================
# 1. CONFIGURATION
# ============================================================

IMAGE_PATH = "~/Downloads/graph.webp"

OUTPUT_CSV = "extracted_graph_points.csv"
OUTPUT_PLOT = "graph_verification.png"
OUTPUT_CHANGES = "percentage_changes.csv"

# Approximate boundaries of the graph's plotting region.
# Coordinates are measured in image pixels.
PLOT_LEFT = 43
PLOT_RIGHT = 1078
PLOT_TOP = 55
PLOT_BOTTOM = 529

# Expected labels, ordered from left to right.
SERIES_LABELS = {
    "GPT": [
        "GPT-5.6 Sol",
        "GPT-6 Astra",
        "GPT-6.1 Sol"
    ],

    "Fable": [
        "Fable 5",
        "Fable 5.1",
        "Opus 5.5"
    ],

    "Grok": [
        "Grok 4.5",
        "Grok 4.6",
        "Grok 4.7"
    ]
}


# ============================================================
# 2. LOAD IMAGE
# ============================================================

img = cv2.imread(str(Path(IMAGE_PATH).expanduser()))

if img is None:
    raise FileNotFoundError(
        f"Could not load image: {IMAGE_PATH}"
    )

hsv = cv2.cvtColor(img, cv2.COLOR_BGR2HSV)

gray = cv2.cvtColor(img, cv2.COLOR_BGR2GRAY)


# ============================================================
# 3. COLOR SEGMENTATION
# ============================================================

# Green series
green_mask = cv2.inRange(
    hsv,
    np.array([65, 55, 50]),
    np.array([100, 255, 255])
)

# Orange series
orange_mask = cv2.inRange(
    hsv,
    np.array([0, 60, 80]),
    np.array([20, 255, 255])
)

# Black series
black_mask = cv2.inRange(
    gray,
    0,
    80
)


# ============================================================
# 4. MARKER DETECTION
# ============================================================

def detect_colored_markers(mask):

    roi = mask[90:510, 70:1080]

    roi = cv2.GaussianBlur(
        roi,
        (5, 5),
        1.2
    )

    circles = cv2.HoughCircles(
        roi,
        cv2.HOUGH_GRADIENT,
        dp=1,
        minDist=50,
        param1=100,
        param2=8,
        minRadius=4,
        maxRadius=10
    )

    if circles is None:
        return []

    points = []

    for x, y, radius in circles[0]:

        points.append((
            float(x + 70),
            float(y + 90)
        ))

    return sorted(
        points,
        key=lambda point: point[0]
    )


green_points = [
    p for p in detect_colored_markers(green_mask)
    if 300 < p[0] < 1050
]

orange_points = [
    p for p in detect_colored_markers(orange_mask)
    if (80 < p[0] < 810) or (p[0] > 900)
]


# Black marker detection.
# Morphological opening removes thin text and connecting lines.

black_roi = black_mask[420:505, 250:1000]

kernel = cv2.getStructuringElement(
    cv2.MORPH_ELLIPSE,
    (5, 5)
)

black_roi = cv2.morphologyEx(
    black_roi,
    cv2.MORPH_OPEN,
    kernel
)

n, labels, stats, centroids = (
    cv2.connectedComponentsWithStats(
        black_roi,
        8
    )
)

black_points = []

for i in range(1, n):

    x, y, w, h, area = stats[i]

    if (
        area >= 70
        and 8 <= w <= 16
        and 8 <= h <= 16
    ):

        black_points.append((
            float(centroids[i][0] + 250),
            float(centroids[i][1] + 420)
        ))

black_points.sort(key=lambda p: p[0])


# ============================================================
# 5. VALIDATE DETECTION
# ============================================================

detected_series = {
    "GPT": green_points,
    "Fable": orange_points,
    "Grok": black_points
}

for series, points in detected_series.items():

    if len(points) != 3:

        raise RuntimeError(
            f"{series}: Expected 3 markers, "
            f"detected {len(points)}. "
            f"Check color thresholds and image quality."
        )


# ============================================================
# 6. NORMALIZE COORDINATES
# ============================================================

def normalize_x(x):

    return (
        (x - PLOT_LEFT)
        / (PLOT_RIGHT - PLOT_LEFT)
    ) * 100


def normalize_y(y):

    return (
        (PLOT_BOTTOM - y)
        / (PLOT_BOTTOM - PLOT_TOP)
    ) * 100


# ============================================================
# 7. BUILD DATASET
# ============================================================

records = []

for series, points in detected_series.items():

    labels = SERIES_LABELS[series]

    for label, (x, y) in zip(labels, points):

        records.append({

            "Series": series,

            "Point": label,

            "Pixel_X": round(x, 2),

            "Pixel_Y": round(y, 2),

            "X_Position_Percent": round(
                normalize_x(x), 2
            ),

            "Y_Position_Percent": round(
                normalize_y(y), 2
            )

        })


df = pd.DataFrame(records)


# ============================================================
# 8. CALCULATE PERCENTAGE CHANGES
# ============================================================

change_records = []

for series in SERIES_LABELS:

    subset = df[
        df["Series"] == series
    ].sort_values("Pixel_X")

    values = subset[
        "Y_Position_Percent"
    ].to_numpy()

    labels = subset[
        "Point"
    ].to_numpy()

    for i in range(len(values) - 1):

        y1 = values[i]
        y2 = values[i + 1]

        # Relative change in normalized vertical position.
        percentage_change = (
            (y2 - y1) / y1
        ) * 100

        change_records.append({

            "Series": series,

            "Transition": (
                f"{labels[i]} -> {labels[i+1]}"
            ),

            "Initial_Y_Percent": y1,

            "Final_Y_Percent": y2,

            "Percentage_Change": round(
                percentage_change, 2
            )

        })


changes_df = pd.DataFrame(change_records)


# ============================================================
# 9. SAVE CSV FILES
# ============================================================

df.to_csv(
    OUTPUT_CSV,
    index=False
)

changes_df.to_csv(
    OUTPUT_CHANGES,
    index=False
)


# ============================================================
# 10. GENERATE VERIFICATION IMAGE
# ============================================================

annotated = cv2.cvtColor(
    img,
    cv2.COLOR_BGR2RGB
)

plt.figure(figsize=(16, 8))

plt.imshow(annotated)

colors = {
    "GPT": "green",
    "Fable": "orange",
    "Grok": "black"
}

for series, points in detected_series.items():

    for label, (x, y) in zip(
        SERIES_LABELS[series],
        points
    ):

        plt.scatter(
            x,
            y,
            s=100,
            facecolors="none",
            edgecolors="red",
            linewidths=2
        )

        plt.annotate(
            f"{normalize_y(y):.1f}%",
            (x, y),
            xytext=(8, -18),
            textcoords="offset points",
            color="red",
            fontsize=10
        )

plt.title("Graph Extraction Verification")

plt.axis("off")

plt.tight_layout()

plt.savefig(
    OUTPUT_PLOT,
    dpi=300,
    bbox_inches="tight"
)

plt.show()


# ============================================================
# 11. PRINT RESULTS
# ============================================================

print("\nEXTRACTED POINTS")
print("=" * 70)

print(
    df.to_string(index=False)
)

print("\nPERCENTAGE CHANGES")
print("=" * 70)

print(
    changes_df.to_string(index=False)
)

print("\nOUTPUT FILES")
print("=" * 70)

print(f"Extracted points: {OUTPUT_CSV}")
print(f"Percentage changes: {OUTPUT_CHANGES}")
print(f"Verification image: {OUTPUT_PLOT}")

