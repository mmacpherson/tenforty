"""The exact solve's acceptance tolerance."""

from fractions import Fraction

SOLVE_TOLERANCE = Fraction(1, 1_000_000)
"""One millionth of a dollar, in the requested output's units. solve_for_income
accepts an input whose exact output is within this distance of the target,
inclusively (the float solver before it compared strictly), where the target
is read as the shortest decimal that round-trips its float. The bound is on
exact values: at very large magnitudes the float the result reports and the
float target can differ by slightly more, while the exact values are within
it."""
