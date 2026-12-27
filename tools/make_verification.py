"""Test record and expected values for the built-in check of the app.

The expected values are calculated with exact fractions and do not use any code of
sdarr. The procedure follows ASTM E3076: every window is evaluated.

usage: python make_verification.py   (writes to ../inst/app/data)
"""
import csv
import math
import random
from fractions import Fraction as F
from pathlib import Path

DATA = Path(__file__).resolve().parent.parent / "inst" / "app" / "data"

# --- test record: Ramberg-Osgood curve with a slope of 69000 MPa and some noise -------
SLOPE, YIELD, EXPONENT = 69000.0, 160.0, 12.0
random.seed(3076)


def record():
    rows = []
    for i in range(361):
        stress = 0.62 * i
        strain = stress / SLOPE + 0.002 * (stress / YIELD) ** EXPONENT
        rows.append((f"{strain + random.gauss(0, 2.5e-6):.8f}",
                     f"{stress + random.gauss(0, 0.12):.5f}"))
    return rows


rows = record()
with open(DATA / "verification_record.csv", "w", newline="") as file:
    writer = csv.writer(file, lineterminator="\n")
    writer.writerow(("strain", "stress"))
    writer.writerow(("", "MPa"))
    writer.writerows(rows)

# --- evaluation with exact fractions --------------------------------------------------
X = [F(a) for a, _ in rows]
Y = [F(b) for _, b in rows]


def regression(x, y):
    n = len(x)
    mx, my = sum(x) / n, sum(y) / n
    sxx = sum((a - mx) ** 2 for a in x)
    sxy = sum((a - mx) * (b - my) for a, b in zip(x, y))
    return sxy / sxx, my - sxy / sxx * mx


def normalize(raised):
    """Shift, find the tangency point, truncate, and normalize (6.2 and 6.3)."""
    x, y = [a - X[0] for a in X], [b - Y[0] for b in Y]
    top = max(y)
    first = next(i for i, b in enumerate(y) if b > F(5, 100) * top)
    x0, y0 = x[first], y[first] + (F(15, 100) + F(5, 100) * raised) * top
    begin = next(i for i, b in enumerate(y) if b > y0)
    slopes = {i: (y[i] - y0) / (x[i] - x0) for i in range(begin, len(x)) if x[i] > x0}
    tangent = max(slopes, key=lambda i: (slopes[i], -i))
    return ([a / x[tangent] for a in x[:tangent + 1]],
            [b / y[tangent] for b in y[:tangent + 1]], x[tangent], y[tangent])


def best_window(x, y):
    """Lowest normalized residual of all windows (6.6)."""
    samples = len(x)
    smallest = max(math.ceil(F(2, 10) * samples), 10)
    # common denominators allow for calculating with integers
    dx = math.lcm(*(a.denominator for a in x))
    dy = math.lcm(*(b.denominator for b in y))
    x, y = [int(a * dx) for a in x], [int(b * dy) for b in y]
    best = None
    for start in range(samples - smallest + 1):
        sx = sy = sxx = syy = sxy = 0
        for end in range(start, samples):
            a, b = x[end], y[end]
            sx, sy, sxx, syy, sxy = sx + a, sy + b, sxx + a * a, syy + b * b, sxy + a * b
            n = end - start + 1
            if n < smallest:
                continue
            r2 = (n * sxy - sx * sy) ** 2, (n * sxx - sx * sx) * (n * syy - sy * sy)
            if best is None or r2[0] * best[1] > best[0] * r2[1]:
                best = (*r2, start, end)
    return best[2], best[3]


raised = 0
while True:
    x, y, xt, yt = normalize(raised)
    start, end = best_window(x, y)
    if end < len(x) - 1:
        break
    raised += 1

m, b = regression(x[start:end + 1], y[start:end + 1])
expected = {"points_normalized": len(x), "points_fit": end - start + 1}
expected["slope"] = m * yt / xt
expected["intercept"] = b * yt - X[0] * expected["slope"] + Y[0]
expected["y_lower"], expected["y_upper"] = Y[start], Y[end]


def deviation(values):
    steps = [q - p for p, q in zip(values, values[1:])]
    mean = sum(steps) / len(steps)
    return math.sqrt(sum((s - mean) ** 2 for s in steps) / (len(steps) - 1))


expected["noise_x"], expected["noise_y"] = deviation(x) / 0.005, deviation(y) / 0.005


def bins(values):
    """Bins of the second differences, the zeroth bin holds 0 to 1/2 (6.5)."""
    second = [abs(r - 2 * q + p) * 4096 for p, q, r in zip(values, values[1:], values[2:])]
    counts = {}
    for s in second:
        number = max(math.ceil(s - F(1, 2)), 0)
        counts[number] = counts.get(number, 0) + 1
    return counts


def most_frequent(counts):
    return max(counts, key=lambda k: (counts[k], -k))


for axis, values in (("x", x), ("y", y)):
    counts = bins(values)
    z = most_frequent({k: v for k, v in counts.items() if k > 0})
    expected[f"resolution_2018_{axis}"] = z / 3
    filled = sorted(counts)
    distances = {}
    for p, q in zip(filled, filled[1:]):
        distances[q - p] = distances.get(q - p, 0) + 1
    expected[f"resolution_2025_{axis}"] = 11 / (12 - math.log2(most_frequent(distances)))

fx, fy = x[start:end + 1], y[start:end + 1]
low, high = min(fx), max(fx)
residual = [q - (m * p + b) for p, q in zip(fx, fy)]
for name, inside in (("first", lambda p: p <= low + (high - low) / 4),
                     ("fourth", lambda p: p >= low + 3 * (high - low) / 4)):
    chosen = [(p, r) for p, r in zip(fx, residual) if inside(p)]
    expected[f"curvature_{name}"] = regression(*zip(*chosen))[0] / (m / 20)
    expected[f"points_{name}"] = len(chosen)
expected["fit_range"] = F(4, 10) / (max(fy) - min(fy))

with open(DATA / "verification_values.csv", "w", newline="") as file:
    writer = csv.writer(file, lineterminator="\n")
    writer.writerow(("quantity", "expected"))
    for name, value in expected.items():
        writer.writerow((name, value if isinstance(value, int) else repr(float(value))))
print("offset raised", raised, "times")
print((DATA / "verification_values.csv").read_text())
