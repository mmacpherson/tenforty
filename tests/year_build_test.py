"""Release boundaries for the spec compiler, sync and distribution builds."""

import hashlib
import json
import tarfile
import zipfile

import pytest

from scripts.check_form_archives import check_archive
from scripts.forms_sync import ROOT, SPEC, released_files, sync

INDEX = SPEC / "generated/released.json"
PACKAGE = ROOT / "src/tenforty/forms"
DEVELOPMENT = SPEC / "development"


def test_release_inventory_and_development_pair():
    """Keep the committed development graph distinct and bound to its manifest."""
    shipped = released_files(INDEX)
    assert shipped.keys() == {p.name for p in PACKAGE.glob("*.json")}
    manifests = list(DEVELOPMENT.glob("us_tax_graph_*.manifest.json"))
    assert manifests
    expected = set()
    for path in manifests:
        manifest = json.loads(path.read_bytes())
        year = manifest["year"]
        graph = DEVELOPMENT / f"us_tax_graph_{year}.json"
        expected.update((graph, path))
        assert year not in shipped.values()
        assert path == graph.with_suffix(".manifest.json")
        assert manifest["stage"] == "development"
        assert (
            manifest["graph_sha256"] == hashlib.sha256(graph.read_bytes()).hexdigest()
        )
        data = json.loads(graph.read_bytes())
        assert data["meta"]["year"] == year
        assert data["nodes"] and data["outputs"] and not data["imports"]
        assert manifest["inventory"]
    assert set(DEVELOPMENT.glob("*.json")) == expected


def test_development_2026_covers_only_the_ordinary_lookup():
    """Bind the declared lines to real input and output nodes, with no return claim."""
    path = DEVELOPMENT / "us_tax_graph_2026.json"
    manifest = json.loads(path.with_suffix(".manifest.json").read_bytes())
    graph = json.loads(path.read_bytes())
    coverage = manifest["coverage"]
    assert coverage == {
        "kind": "ordinary_tax_lookup",
        "form": "us_1040_tax_table",
        "filing_statuses": [
            "Single",
            "Married/Joint",
            "Married/Sep",
            "Head_of_House",
            "Widow(er)",
        ],
        "required_input": {
            "line": "L15",
            "node": "us_1040_tax_table_L15_taxable_income",
        },
        "output": {"line": "L16", "node": "us_1040_tax_table_L16_tax"},
    }
    for role, nodes in (("required_input", "inputs"), ("output", "outputs")):
        (node_id,) = graph[nodes]
        assert graph["nodes"][str(node_id)]["name"] == coverage[role]["node"]


@pytest.mark.parametrize(
    "fault",
    ["extra", "missing", "wrong year", "bad digest", "development", "stale target"],
)
def test_sync_rejects_before_touching_package(tmp_path, fault):
    """Each invalid source or destination must leave every packaged byte intact."""
    dist = tmp_path / "dist"
    target = tmp_path / "forms"
    dist.mkdir()
    target.mkdir()
    index = tmp_path / "index.json"
    index.write_bytes(b'[[2000, ["us_example_2000.json"]]]')
    name = "us_example_2000.json"
    (target / name).write_bytes(b"original")
    graph = {"meta": {"year": 2000, "form_id": "us_example"}, "nodes": {"0": {}}}
    (dist / name).write_bytes(json.dumps(graph).encode())
    graph["meta"]["form_id"] = "resolved"
    resolved = json.dumps(graph).encode()
    (dist / "us_tax_graph_2000.json").write_bytes(resolved)
    manifest = {"year": 2000, "graph_sha256": hashlib.sha256(resolved).hexdigest()}
    if fault == "extra":
        (dist / "us_tax_graph_2099.json").touch()
    elif fault == "missing":
        (dist / name).unlink()
    elif fault == "wrong year":
        manifest["year"] = 2099
    elif fault == "bad digest":
        manifest["graph_sha256"] = "0" * 64
    elif fault == "development":
        manifest["stage"] = "development"
    else:
        (target / "extra.json").touch()
    (dist / "us_tax_graph_2000.manifest.json").write_bytes(
        json.dumps(manifest).encode()
    )
    before = {p: p.read_bytes() for p in target.iterdir()}
    with pytest.raises(ValueError):
        sync(dist, target, index)
    assert {p: p.read_bytes() for p in target.iterdir()} == before


@pytest.mark.parametrize("suffix", [".whl", ".tar.gz"])
def test_archive_check_rejects_a_development_graph(tmp_path, suffix):
    """Check a complete archive before and after injecting an unlisted graph."""
    artifact = tmp_path / ("example" + suffix)
    prefix = "tenforty/forms/" if suffix == ".whl" else "example/src/tenforty/forms/"
    names = [prefix + name for name in released_files(INDEX)]

    def build():
        if suffix == ".whl":
            with zipfile.ZipFile(artifact, "w") as wheel:
                for name in names:
                    wheel.writestr(name, b"")
        else:
            with tarfile.open(artifact, "w:gz") as sdist:
                for name in names:
                    sdist.addfile(tarfile.TarInfo(name))

    build()
    check_archive(artifact)
    names.append(prefix + "us_tax_graph_2099.json")
    build()
    with pytest.raises(ValueError, match="2099"):
        check_archive(artifact)
