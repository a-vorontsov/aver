# Shared helpers so output matches Aver's formatting exactly.
from __future__ import print_function
import sys


def out(value):
    """Print like Aver's println: floats as their shortest repr, bools as
    true/false."""
    if isinstance(value, bool):
        text = "true" if value else "false"
    elif isinstance(value, float):
        text = repr(value)
    else:
        text = str(value)
    sys.stdout.write(text + "\n")


def put(value):
    """Print like Aver's print (no newline)."""
    sys.stdout.write(str(value))


def newton_sqrt(x):
    # Same as the Aver benchmarks' sqrt, so results match bit for bit.
    if x == 0.0:
        return 0.0
    g = x
    for _ in range(40):
        g = (g + x / g) / 2.0
    return g
