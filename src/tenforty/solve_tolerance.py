"""The exact solve's acceptance tolerance."""

from fractions import Fraction

SOLVE_TOLERANCE = Fraction(1, 1_000_000)
"""Dollars. solve_for_income accepts an input whose exact output is within this
distance of the target, inclusively, where the target is read as the shortest
decimal that round-trips its float. Not yet a settled public contract."""
