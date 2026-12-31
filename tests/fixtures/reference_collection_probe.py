"""Pytest plugin: print each collected test that needs the tests' OTS reference.

Loaded with ``-p tests.fixtures.reference_collection_probe`` by
tests/reference_collection_test.py, which reads what an installed wheel's
``--without-ots-reference`` run would deselect without needing a wheel.
"""

import pytest

PREFIX = "NEEDS-OTS-REFERENCE "
COLLECTED = "COLLECTED "


@pytest.hookimpl(trylast=True)
def pytest_collection_modifyitems(config, items):
    """Report the decision ``tests/conftest.py`` makes for every item."""
    from tests.conftest import needs_ots_reference

    for item in items:
        print(COLLECTED + item.nodeid)
        if needs_ots_reference(item):
            print(PREFIX + item.nodeid)
