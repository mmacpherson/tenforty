## Generate Cython Module Interface Against Open Tax Solver

To enable the use of the [Open Tax
Solver](https://opentaxsolver.sourceforge.net/) (OTS) C code as a library, the
code in this folder generates a C++ amalgamation and a Cython wrapper that
provide entrypoints into the C++ functions.

### Overview of Generation Process

OTS ships with numerous binary files each tax year, each mapping to a C source
file, e.g. there's a `taxsolve_US_1040_2021` binary associated with the source
file `taxsolve_US_1040_2021.c` and one local include `taxsolve_routines.c`. That pattern repeats
for each of the other binaries, e.g. the 1040 Schedule C and state solvers.

One might have structured this python package so that it e.g. auto-downloads the
right OTS distribution for your platform, and uses the binaries as provided. Or
it could perhaps include the c source, and then use a build step to precompile
each of the binaries into a wheel for the various platforms.  That has the
advantage of being less "intrusive" than building an amalgamation, perhaps at
the expense of shifting complexity elsewhere.

We got the idea of amalgamating the sources from Richard Hipp and the SQLite
team's writeup [here](https://sqlite.org/amalgamation.html), and thought that
might be a nice way to approach this. The arguable advantage is the simplicity;
this converts the dozens of executables over several tax years into a couple of
libraries, which are conveniently wrapped with Cython. (Our experience with
C/C++ is limited, and if any wizards out there would like to share their more
elegant solutions we'd love to learn!)

A key objective has been to disturb the original C sources as little as
possible. The main mechanism we've used has been to tuck each individual OTS
`.c` form source file into a C++ namespace, and nest those per-form namespaces
into a tax-year namespace, so each form is tucked into its own little sandbox.
Since each of the forms include `taxsolve_routines.c`, we inline that within the
tax-year namespace, as a sibling of the per-form namespace, so that it those
routines are available to each of the per-form namespaces.

``` c++
namespace OpenTaxSolver2018 {
  // shared include inlined here ...
...
  namespace taxsolve_US_1040_2018 {
  namespace taxsolve_MA_1_2018 { // I.e. Massachusetts solver ...
```

Because many programs share one file, we `#undef` each of the `#defines`
before exiting the namespace, to avoid collisions.

### Two outputs, split by tax year

The years are split at `SPLIT_YEAR` in `amalgamate.py` (`OTS_OUTPUTS`) into two
complete, independent outputs, each built as its own extension module:

| Output directory   | Years     | Amalgamation                     | Module                      |
|--------------------|-----------|----------------------------------|-----------------------------|
| `otslib/`          | 2018-2023 | `ots_amalgamation.cpp`           | `tenforty.otslib`           |
| `otslib_from2024/` | 2024 on   | `ots_amalgamation_from2024.cpp`  | `tenforty.otslib_from2024`  |

Each year's namespace is moved whole: it is byte-for-byte what one amalgamation
of every year would hold. Each output's `ots.pyx` dispatches only its own years
and resets only its own years' file-scope state. The generated
`_ots_modules.py` maps each module to its years, and
`tenforty._ots_extension` sends each call to the module that holds its year.

Each OTS program expects a process to itself, so its file-scope variables
are only ever set by their initializers. `amalgamate.py` lists them
(`file_scope_variables`), and each `ots.pyx` copies them when its module is
imported and copies them back before every native call
(`_restore_fresh_process_state`). The OTS source is not changed for this; see
[docs/ots-patches.md](../docs/ots-patches.md#fresh-process-state-is-restored-in-the-binding-not-patched).

Beyond that restructuring, every change to OTS source is a registered
portability or memory-safety patch: see `ots_patches.py` and
[docs/ots-patches.md](../docs/ots-patches.md). `amalgamate.py` applies only
registered patches, and stops if one matches other than its entry expects.

### Source File Guide

| File                    | Notes                                                             |
|-------------------------|-------------------------------------------------------------------|
| `amalgamate.py`         | Generates C++ amalgamation from OTS source distribution tarballs. |
| `ots.template.pyx`      | Cython interface template.                                        |
| `ots-releases/`         | OTS tarballs as released.                                         |


### Generated File Guide

When run, the above code creates a directory called `generated/`, with the following contents:

| File                    | Notes                                                             |
|-------------------------|-------------------------------------------------------------------|
| `_ots_form_models.py`   | Programmatically-generated representations of required fields for all OTS forms. |
| `_ots_modules.py`       | Map from each OTS extension module to the tax years it holds. |
| `{output}/{amalgamation}`   | Amalgamated C++ source file combining the output's OTS form C files. |
| `{output}/ots_{year}_{form}.pxd`        | Cython interface files exposing each of the form calls from the output's amalgamation.|
| `{output}/ots.pyx`        | Completion of `ots.template.pyx` with the output's interface files.|

`{output}` is `otslib` or `otslib_from2024`, as in the table above.
| `ots-releases/`         | OTS tarballs as released.                                         |


### Building the Amalgamation

The code depends on the external python library `click`. That should be
installed if you've created the virtual environment using the `Makefile` in this
repository's root, or you may install it manually.

The `Makefile` provides three recipes:

| Target | Notes |
|--------|-------|
| `make` (aka `make generated`) | Run the amalgamation script, writing output under `generated/`. |
| `make install` | Copy the generated files into the `tenforty` package. |
| `make clean` | Clean up; remove `generated/`. |

One may thus idempotently regenerate and install the cython amalgamation into
the right place in the `tenforty` package by running:

``` sh
make clean && make generated && make install
```

then run the pre-commit hooks, which normalise whitespace in the generated
files.
