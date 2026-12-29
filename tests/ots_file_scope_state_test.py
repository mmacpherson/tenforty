"""The binding restores every file-scope variable the vendored OTS source declares.

``ots/amalgamate.py`` reads each program's file-scope declarations
(``file_scope_variables``) and writes them into ``ots.pyx`` as the list the
binding snapshots when its module is imported and copies back before every native call.
The restore is only as complete as that list, so these tests hold the list to
the source three ways:

- the scan knows every kind of file-scope statement in the tracked releases
  and stops on one it does not, and on a ``static`` inside a function, which
  is state the restore cannot reach by name;
- the committed binding lists every variable the scan finds, asserts at
  compile time that a byte copy restores each one, and reads its native
  tables only through indexes it has checked;
- the compiled extension's own symbol table agrees: every writable object
  the linker placed in an OTS namespace is in the list. This check does not
  share the scan's reading of the source.

``tests/ots_fresh_process_state_test.py`` has the behaviour.
"""

import re
import shutil
import subprocess
import sys
from functools import cache
from pathlib import Path

import pytest

from tests.fixtures.ots_reference import OTS_REFERENCE_FROM_YEAR, reference

REPO = Path(__file__).resolve().parent.parent
OTS_DIR = REPO / "ots"
TARBALLS = sorted((OTS_DIR / "ots-releases").glob("OpenTaxSolver*.tgz"))
PACKAGE_DIR = REPO / "src" / "tenforty"

sys.path.insert(0, str(OTS_DIR))
import amalgamate  # noqa: E402

OUTPUTS = amalgamate.OTS_OUTPUTS
COMPILED_OUTPUTS = [
    pytest.param(output, marks=pytest.mark.requires_ots_reference)
    if output.holds(OTS_REFERENCE_FROM_YEAR)
    else output
    for output in OUTPUTS
]


@cache
def _state() -> dict[tuple[int, str], list[str]]:
    source_groups: dict = {}
    for tarball in TARBALLS:
        groups, _ = amalgamate.process_ots_tarball(str(tarball))
        source_groups |= groups
    patched = dict(
        amalgamate.postprocess_source_groups(key, group)
        for key, group in source_groups.items()
    )
    return amalgamate.file_scope_state(patched)


def _years() -> list[int]:
    return sorted({year for year, _ in _state()})


def test_the_scan_names_each_kind_of_variable_declaration():
    """Scalars, arrays, pointers, initialised tables, struct objects and statics."""
    source = """\
/* int commented_out=0; */
#define MAX_LINES 1000
float thisversion=17.01;
double SchedA[MAX_LINES], SchedD[MAX_LINES];
int Do_SchedD=No, Do_QDCGTW=No, Do_SDTW=No;   // int in_a_line_comment;
char *Your1stName="", Town[2048]="a;b";
double brkpt[4][9]={ { 0.0, 9700.0 }, { 0.0, 19400.0 } };
struct FedReturnData { double fedline[MAX_LINES]; int Exception; } LastYearsReturn;
struct capgain_record { char *comment; struct capgain_record *nxt; } *short_trades=0, *long_trades=0;
struct date_record yourDOB, spouseDOB;
static unsigned int num_L10_losses = 0;
static FORM_IMPORT_DEF f1040_imp_defs[] = { {"L11", &f1040i.L11} };
int f1040_imp_defs_size = sizeof(f1040_imp_defs)/sizeof(FORM_IMPORT_DEF);
FILE *infile=0, *outfile=0;
int counts[(1+2)], grid[sizeof(double)][MAX_LINES];
struct Pair pair = {0,0};
"""
    assert amalgamate.file_scope_variables(source.splitlines()) == [
        "thisversion",
        "SchedA",
        "SchedD",
        "Do_SchedD",
        "Do_QDCGTW",
        "Do_SDTW",
        "Your1stName",
        "Town",
        "brkpt",
        "LastYearsReturn",
        "short_trades",
        "long_trades",
        "yourDOB",
        "spouseDOB",
        "num_L10_losses",
        "f1040_imp_defs",
        "f1040_imp_defs_size",
        "infile",
        "outfile",
        "counts",
        "grid",
        "pair",
    ]


def test_the_scan_leaves_out_what_holds_no_state():
    """Types, prototypes, functions and their locals, and ``const`` objects."""
    source = """\
typedef struct TAX_TABLE { double low; double rate; } TAX_TABLE, *P_TAX_TABLE;
struct date_rec { int month, day, year; };
enum { ONE, TWO };
const double EXEMPTION_CREDIT = 256.0;
void consume_leading_trailing_whitespace( char *line );
static void decode_command_line_args( int argc, char* argv[] );
static double checked_strtod( const char* const word, const unsigned int idx );
double smallerof( double a, double b ) { double local = a; if (a < b) return local; else return b; }
int main( int argc, char *argv[] )
{
 int j, k = 0;
 char word[4000] = "{";
 return 0;
}
"""
    assert amalgamate.file_scope_variables(source.splitlines()) == []


@pytest.mark.parametrize(
    "source",
    [
        "int tally( int amount ) { static int total = 0; total += amount; return total; }",
        "double (*rate_function)( double ) = 0;",
        "const char *label = 0;",
        "extern int shared_elsewhere;",
        "int unterminated = 0",
        "int (counts)[3];",
        "int tally( int amount ) = 0;",
        "struct Pair pair {};",
        "std::string owner;",
    ],
    ids=[
        "static-local",
        "function-pointer",
        "pointer-to-const",
        "extern",
        "no-end",
        "parenthesised-declarator",
        "initialised-prototype",
        "brace-initialised-without-equals",
        "scoped-type",
    ],
)
def test_the_scan_stops_on_a_statement_it_does_not_know(source):
    """Regeneration fails rather than restore less than the source declares."""
    with pytest.raises(amalgamate.FileScopeParseError):
        amalgamate.file_scope_variables(source.splitlines())


def test_the_scan_reads_every_tracked_program():
    """Every program of every tracked release, and each year's shared routines."""
    state = _state()
    assert _years() == list(range(2018, 2026))
    for year in _years():
        assert state[(year, "US_1040")], year
        assert state[(year, "routines")], year


@pytest.mark.parametrize(
    ("program", "name"),
    [
        ("US_1040", "Do_SDTW"),
        ("US_1040", "Do_QDCGTW"),
        ("US_1040", "Do_SchedD"),
        ("US_1040", "collectibles_gains"),
        ("routines", "do_all_caps"),
        ("routines", "L"),
    ],
)
def test_the_flags_known_to_leak_are_listed_for_every_year(program, name):
    """The worksheet flags of tenforty-pc3e and -3yk0, and the caps flag of OTS-P4."""
    for year in _years():
        scope = f"OpenTaxSolver{year}"
        if program != "routines":
            scope += f"::taxsolve_{program}_{year}"
        assert f"{scope}::{name}" in _state()[(year, program)], year


def test_the_2025_age_flags_are_listed():
    """Report 15's flags, which the binding also clears by name."""
    names = _state()[(2025, "US_1040")]
    for flag in ("over65you", "over65spouse"):
        assert f"OpenTaxSolver2025::taxsolve_US_1040_2025::{flag}" in names


@pytest.mark.parametrize("output", OUTPUTS, ids=lambda output: output.package)
def test_the_committed_binding_restores_every_variable_the_scan_finds(output):
    """Each module's binding holds a slot for every variable of the years it holds."""
    binding = (PACKAGE_DIR / output.package / "ots.pyx").read_text(encoding="utf-8")
    slots = set(re.findall(r"TENFORTY_SLOT\((OpenTaxSolver[\w:]+)\)", binding))
    expected = {
        name
        for (year, _), names in _state().items()
        if output.holds(year)
        for name in names
    }
    assert expected
    assert slots == expected
    asserted = re.findall(r"TENFORTY_COPYABLE\((OpenTaxSolver[\w:]+)\)", binding)
    assert sorted(asserted) == sorted(expected)
    restore = binding.partition("cdef void _restore_fresh_process_state(")[2]
    restore = restore.partition("\ndef ")[0]
    assert "_fresh_state_restore(program)" in restore
    assert "_fresh_state_restore(routines)" in restore


@pytest.mark.parametrize("output", OUTPUTS, ids=lambda output: output.package)
def test_the_binding_checks_every_index_before_a_native_table_is_read(output):
    """Each index comes from a private map and is range-checked before use.

    The dispatch resolves the program once and passes that index on; the
    native side refuses an index outside its table as well.
    """
    binding = (PACKAGE_DIR / output.package / "ots.pyx").read_text(encoding="utf-8")
    assert "cdef dict _OTS_KEY_TO_INDEX = {" in binding
    assert "cdef dict _OTS_ROUTINES_INDEX = {" in binding
    checked = "_checked_program(_program_index(year, form))"
    checked_routines = "_checked_program(_routines_index(year))"
    evaluate = binding.partition("\ndef _evaluate_form(")[2]
    diagnostic = binding.partition("\ndef _changed_file_scope_state(")[2]
    diagnostic = diagnostic.partition("\ndef ")[0]
    for body in (evaluate, diagnostic):
        assert body.count(checked) == 1
        assert body.count(checked_routines) == 1
        assert "_OTS_KEY_TO_INDEX" not in body
        assert "_OTS_ROUTINES_INDEX" not in body
    assert "_ots_get_function(program)" in evaluate
    assert "_restore_fresh_process_state(year, form, program, routines)" in evaluate
    for guarded in (
        "if (!has_program(program)) return;",
        "return has_program(program) ? programs[program].count : 0;",
        "if (!has_slot(program, slot)) return 0;",
    ):
        assert guarded in binding


def _compiles(tmp_path: Path, declaration: str) -> subprocess.CompletedProcess:
    """Compile the generated restore code over one file-scope object."""
    names = ["probe::object"]
    state = {(2099, "probe"): names, (2099, "routines"): names}
    code = amalgamate.generate_fresh_state_code(state, {2099: {"probe": "main"}})
    source = tmp_path / "probe.cpp"
    source.write_text(
        f"#include <string>\nnamespace probe {{ {declaration} }}\n{code}\n"
        "int main() { return tenforty_fresh_process::snapshot() ? 0 : 1; }\n",
        encoding="utf-8",
    )
    return subprocess.run(
        [shutil.which("c++"), "-c", source.name, "-o", "probe.o"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )


def test_the_generated_code_refuses_an_object_a_byte_copy_cannot_restore(tmp_path):
    """The static assertion stops the build; the scan alone cannot know a type.

    Skips where there is no C++ compiler.
    """
    if shutil.which("c++") is None:
        pytest.skip("no C++ compiler to build the generated restore code")
    assert _compiles(tmp_path, "double object[3];").returncode == 0
    refused = _compiles(tmp_path, "std::string object;")
    assert refused.returncode != 0
    assert "a byte copy does not restore probe::object" in refused.stderr


_INDEX_PROBE = """
#include <cstring>
namespace probe { int object = 7; }
%s
namespace fresh = tenforty_fresh_process;
int main() {
    if (!fresh::snapshot()) return 1;
    if (fresh::program_count() != 2) return 2;
    probe::object = 9;
    fresh::restore(-1);
    fresh::restore(2);
    if (probe::object != 9) return 3;
    if (fresh::slot_count(-1) != 0 || fresh::slot_count(2) != 0) return 4;
    if (std::strcmp(fresh::slot_name(-1, 0), "") != 0) return 5;
    if (std::strcmp(fresh::slot_name(2, 0), "") != 0) return 6;
    if (std::strcmp(fresh::slot_name(0, 1), "") != 0) return 7;
    if (fresh::slot_changed(-1, 0) || fresh::slot_changed(2, 0)) return 8;
    if (fresh::slot_changed(0, 1)) return 9;
    if (fresh::slot_count(0) != 1) return 10;
    if (std::strcmp(fresh::slot_name(0, 0), "probe::object") != 0) return 11;
    if (!fresh::slot_changed(0, 0)) return 12;
    fresh::restore(0);
    if (probe::object != 7 || fresh::slot_changed(0, 0)) return 13;
    return 0;
}
"""


def test_the_generated_code_ignores_an_index_outside_its_tables(tmp_path):
    """A negative or past-the-end program or slot reads and writes nothing.

    The exit status names the first check that failed. Skips where there is
    no C++ compiler.
    """
    if shutil.which("c++") is None:
        pytest.skip("no C++ compiler to build the generated restore code")
    names = ["probe::object"]
    state = {(2099, "probe"): names, (2099, "routines"): names}
    code = amalgamate.generate_fresh_state_code(state, {2099: {"probe": "main"}})
    (tmp_path / "probe.cpp").write_text(_INDEX_PROBE % code, encoding="utf-8")
    subprocess.run(
        [shutil.which("c++"), "probe.cpp", "-o", "probe"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=True,
    )
    ran = subprocess.run([tmp_path / "probe"], check=False)
    assert ran.returncode == 0


@pytest.mark.requires_ots
@pytest.mark.parametrize("output", COMPILED_OUTPUTS, ids=lambda output: output.package)
def test_the_compiled_module_keeps_its_index_maps_private(output):
    """Python cannot reach or rebind the maps, and an unknown key raises."""
    from tenforty import _ots_extension

    year = next(year for year in _years() if output.holds(year))
    with reference():
        module = _ots_extension.load_ots_module(year)
    assert not hasattr(module, "_OTS_KEY_TO_INDEX")
    assert not hasattr(module, "_OTS_ROUTINES_INDEX")
    assert (year, "US_1040") in module._served_forms()
    with pytest.raises(ValueError, match="Unknown year/form"):
        module._changed_file_scope_state(year, "No_Such_Form")
    with pytest.raises(ValueError, match="Unknown year/form"):
        module._changed_file_scope_state(1999, "US_1040")
    with pytest.raises(ValueError, match="Unknown year/form"):
        module._evaluate_form(year, "No_Such_Form", "")


_WRITABLE_SECTIONS = "BbDd"


def _writable_ots_objects(extension: Path) -> set[str]:
    """Name every object ``nm`` places in a writable section of an OTS namespace."""
    listing = subprocess.run(
        ["nm", "--demangle", str(extension)],
        capture_output=True,
        text=True,
        check=False,
    )
    names = set()
    for line in listing.stdout.splitlines():
        _, _, rest = line.partition(" ")
        section, _, name = rest.partition(" ")
        if section in _WRITABLE_SECTIONS and name.startswith("OpenTaxSolver"):
            names.add(name)
    return names


@pytest.mark.requires_ots
@pytest.mark.parametrize("output", COMPILED_OUTPUTS, ids=lambda output: output.package)
def test_the_linker_places_no_writable_ots_object_outside_the_list(output):
    """The compiled module's symbol table has no OTS state the scan missed.

    A function-local ``static`` would appear here as ``function()::name``, and
    a declaration the scan misread under another name; either fails. Skips
    where ``nm`` is missing, cannot read the extension, or finds no symbols.
    """
    if shutil.which("nm") is None:
        pytest.skip("no nm to read the extension's symbol table")
    from tenforty import _ots_extension

    year = next(year for year in _years() if output.holds(year))
    with reference():
        extension = Path(_ots_extension.load_ots_module(year).__file__)
    placed = _writable_ots_objects(extension)
    if not placed:
        pytest.skip("nm lists no OTS object in the extension's symbol table")
    listed = {
        name
        for (held, _), names in _state().items()
        if output.holds(held)
        for name in names
    }
    assert placed - listed == set()
