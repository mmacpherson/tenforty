"""The exact solve's acceptance tolerance."""

from fractions import Fraction

SOLVE_TOLERANCE = Fraction(1, 1_000_000)
"""In the requested output's units. solve_for_income accepts an input whose
exact output is within this distance of the target, inclusively, where the
target is read as the shortest decimal that round-trips its float. The bound is
on exact values: the float the result reports and the float target can differ
by more than it at large magnitudes, where adjacent floats are further apart.
Not yet a settled public contract."""
