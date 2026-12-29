# Patches to vendored OpenTaxSolver

We vendor OpenTaxSolver (OTS); we do not fork it. `ots/amalgamate.py` turns
the tracked release tarballs into two amalgamations, split by tax year:
`src/tenforty/otslib/ots_amalgamation.cpp` (2018-2023) and
`src/tenforty/otslib_from2024/ots_amalgamation_from2024.cpp` (2024 on). Patches
apply per program and year, the same whichever amalgamation holds the year.
The only edits it may make to OTS source are:

- **portability**, which covers exactly two things and nothing else:
  - making the source compile as C++;
  - the narrow executable-to-library control-flow adaptation, where an entry
    point returns an error instead of terminating the host process.

  State resets are not portability.
- **memory safety**: stopping reads or writes out of bounds or of
  uninitialised memory.

No applied patch is outside both classes. OTS-P4, the `do_all_caps` state
reset, was the one exception; it is retired, and the reset now lives in the
Cython binding (`_restore_fresh_process_state` in `ots/ots.template.pyx`),
which restores fresh-process state before every native call.

## Fresh-process state is restored in the binding, not patched

OTS ships each form as its own program and runs one return per process. The
initializers of its file-scope variables are the only reset it has. tenforty
runs every return in one process, so without a restore a return inherits
whatever an earlier one left behind. A raw 1040 with `Collectibles` left
`Do_SDTW` set, and the next ordinary return's 2018 or 2019 AMT moved off zero
(tenforty-pc3e).

The vendored source is not changed for this. Instead:

- `amalgamate.py` (`file_scope_variables`) lists every mutable file-scope
  variable of every program and of each year's shared routines: 1,357 across
  the tracked releases.
- Each module's `ots.pyx` copies them once, when the module is imported and no
  program has run.
- `_restore_fresh_process_state` copies them back, for the program about to
  run and its year's routines, before every native call. Federal, state,
  subordinate and raw-form calls all go through it.

The scan leaves a statement out only when it recognises it as holding no
state (a typedef, a type definition, a prototype, a `const` object). It
stops regeneration on any other statement it does not know, and on a
`static` inside a function, which the restore could not reach by name.
`tests/ots_file_scope_state_test.py` also checks the list against the
compiled extension's symbol table, and
`tests/ots_fresh_process_state_test.py` compares calls in sequence with the
same calls in a fresh process.

The restore covers file-scope variables only, and it reclaims nothing.

- It copies each variable's bytes back and never follows a pointer, so it
  neither closes a file nor frees memory. Every pointer's initial value in
  the tracked releases is null or the address of a static object.
- OTS frees some of what it allocates and not the rest, and an error path
  can return with files still open: on the one error path measured, each
  failing call left two. A fresh process hides both; tenforty does not.
  Neither is tracked or bounded here.
- The generated code asserts at compile time that every listed variable is
  trivially copyable, so a type a byte copy cannot restore stops the build.
- Nothing here makes OTS safe to call from two threads at once.

Even these must not change a figure OTS computes on a platform where the
original source is well defined. A tax-logic defect is never patched: it is
reported upstream and recorded as a strict-xfail (see `AGENTS.md`).

Every patch is registered in `ots/ots_patches.py`. This page shows that
registry, and `tests/ots_patch_registry_test.py` fails if the two disagree.

## What a patch needs

1. **A registry entry** in `ots/ots_patches.py`:
   - an ID (`OTS-Pn`, numbered in order) and the patch function's name;
   - a class, `portability` or `memory-safety` and nothing else;
   - its scope, plus the exact number of matches it makes in each program and
     year;
   - its effect on computed figures, with the reasoning;
   - a status, the upstream report, and its witnesses.
2. **A source witness** in `tests/ots_patch_registry_test.py`: a predicate
   that finds the defect in the *unpatched* source of the tracked tarballs.
   - The witness must find the defect in exactly the programs and years the
     entry patches.
   - Where feasible, add a **behavioral witness**: a test that runs the
     unpatched program and shows the defect changing a result. An
     uninitialised read, for example, can be made deterministic by compiling
     with clang's `-ftrivial-auto-var-init=pattern` against `=zero`.
     - A behavioral witness skips, rather than fails, when its toolchain is
       missing, and it is not graph-marked.
     - If the unpatched program fails earlier on another registered defect,
       the witness applies that patch first, and the entry names it in
       `witness_depends_on`.
3. **An upstream report** staged in `docs/upstream-ots-reports.md`, drafted
   only; Mike sends.
   - A portability change needs none when the original is correct for how OTS
     is meant to be built and run, as standalone C programs. The entry says
     so.
4. **An exact match.** The patch function returns how many matches it made.
   - `amalgamate.py` runs every active patch on every program and stops with
     `PatchMatchError` if any count differs from the registry, including a
     match outside the registered scope.
   - So when a new OTS release changes the code a patch targets, regeneration
     fails loudly instead of silently patching less, or more.

## Lifecycle

| Status | Meaning |
|---|---|
| `active` | Applied; no upstream report is needed or staged. |
| `reported-upstream` | Applied; an upstream report is drafted or sent. |
| `fixed-upstream` | Applied to the tracked releases that still have the defect; a later OTS release has fixed it. |
| `retired` | The function is removed. The entry stays as the history record, with the date and the release that made it unnecessary. |

**Retiring a patch.**
1. When a tracked release no longer has a defect, its source witness fails
   and says *retire OTS-Pn (or narrow its scope), update the registry*, the
   way a strict xfail flips once a release carries the correction.
2. Remove the patch function, or narrow its `matches`.
3. Set the status to `retired` with the date and the release, and regenerate.

**Restoring a patch.** A retired entry's witness asserts the defect stays
absent. If a new tarball reintroduces the defect, the witness fails and says
to restore the patch.

**Replacing a patch outside the vendored source.** A retired entry with a
`replacement` had its fix moved elsewhere, as OTS-P4's reset moved into the
Cython binding. The defect is still upstream, so its witness asserts the
reverse: the defect stays present in every tracked year, and fails once a
release fixes it, which is the signal to remove the replacement.

**Regenerating.** Run `uv run make -C ots clean generated install` (it runs
`amalgamate.py` over every tarball in `ots/ots-releases/`), then the
pre-commit hooks.
`test_committed_amalgamation_is_what_the_registry_generates` checks that each
committed amalgamation is exactly what the registry produces, and
`test_each_year_namespace_is_byte_identical_to_a_single_amalgamation` that the
split by year changes no byte inside any year's namespace.

**Re-rendering this page.** Run `uv run python ots/ots_patches.py` after
changing the registry; the section below is generated.

## The registry

<!-- ots-patches:start (generated by ots/ots_patches.py; do not edit) -->

| ID | Patch function | Class | Scope | Status |
|---|---|---|---|---|
| OTS-P1 | `patch_add_pdf_markup` | portability | taxsolve_routines.c, 2018-2025 | active |
| OTS-P2 | `patch_mystrndup_cpp_compat` | portability | taxsolve_routines.c, 2025 | active |
| OTS-P3 | `patch_exit_to_return` | portability | every form program, 2018-2025 | active |
| OTS-P4 | removed | none: state restoration, moved to the Cython binding | every form program, 2018-2025 | retired, replaced outside the vendored source |
| OTS-P5 | `patch_az_widow_std_deduction` | memory-safety | AZ_140, 2023-2025 | reported-upstream |
| OTS-P6 | `patch_show_fname_init_or_40` | memory-safety | OR_40, 2024 | fixed-upstream |
| OTS-P7 | `patch_f6781_cpp_compat` | portability | f6781, 2025 | active |
| OTS-P8 | removed | portability | taxsolve_routines.c, OpenTaxSolver2025_23.05 | retired |
| OTS-P9 | removed | memory-safety | taxsolve_routines.c, 2025 | retired |
| OTS-P10 | `patch_or_40_sch_a_zero_init` | memory-safety | OR_40, 2024-2025 | reported-upstream |
| OTS-P11 | `patch_grablinealloc_trim_bound` | memory-safety | taxsolve_routines.c, 2024 | reported-upstream |
| OTS-P12 | `patch_ca540_name_truncation_bound` | memory-safety | CA_540, 2018-2020 | reported-upstream |

### OTS-P1: Rename the C++ reserved word `new` in `add_pdf_markup`.

- **Patch function:** `patch_add_pdf_markup`
- **Class:** portability
- **Scope:** taxsolve_routines.c, 2018-2025
- **Required matches:** 2018-2020: routines 9; 2021-2025: routines 14 (whole-word `new` tokens renamed `_new` in the function body)
- **Effect on computed figures:** None on any platform: a local identifier is renamed consistently within one function, so the compiled code is the same.
- **Status:** active
- **Upstream:** Not applicable: OTS ships C, where `new` is an ordinary identifier. Compiling it as C++ is our choice, not an upstream defect.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P1]`

### OTS-P2: Cast `memset(malloc(...))` to `char*` in `mystrndup`.

- **Patch function:** `patch_mystrndup_cpp_compat`
- **Class:** portability
- **Scope:** taxsolve_routines.c, 2025
- **Required matches:** 2025: routines 1 (casts added)
- **Effect on computed figures:** None on any platform: C converts the `void*` to `char*` implicitly; the cast states the same conversion for C++.
- **Status:** active
- **Upstream:** Not applicable: the implicit `void*` conversion is valid C. Compiling it as C++ is our choice.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P2]`

### OTS-P3: Turn `exit(N)` in each program's `main` into a flushed `return N`.

- **Patch function:** `patch_exit_to_return`
- **Class:** portability
- **Scope:** every form program, 2018-2025
- **Required matches:** 2018-2025: every form program 1 (`main` bodies rewritten (with no `exit(` left in them))
- **Effect on computed figures:** Same error status; no intended change to any successful computation. The rewrite touches only the paths where `main` ends the program: OTS's `exit` would end the Python process, and the `return` hands the Cython wrapper the same status after flushing the output file, as `exit` would have.
- **Status:** active
- **Upstream:** Not applicable: OTS is a set of command-line programs, for which `exit` is correct. Running them in-process is our choice.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P3]`, `tests/ots_patch_registry_test.py::test_exit_rewrite_follows_main_braces_only`
- **Note:** Approved as portability by Mike's ruling of 2026-11-06: an entry point that returns an error instead of terminating the host process is the one control-flow adaptation portability covers. Not contained: the 302 `exit()` calls in helper functions outside `main` (all years, routines included) still end the interpreter. For example, `evaluate_form(year=2024, federal_form_id='US_1040', federal_form_values={'L1a': 'not-a-number'})` exits the Python process with status 1 and no traceback.

### OTS-P4: Reset `do_all_caps` to 0 at the top of each program's `main` (`patch_reset_globals`).

- **Patch function:** removed
- **Class:** none: state restoration, moved to the Cython binding
- **Scope:** every form program, 2018-2025
- **Required matches:** none (retired) (none: retired)
- **Effect on computed figures:** None: removing the patch removes only its 140 inserted resets from ots_amalgamation.cpp. `do_all_caps` only upper-cases the text lines a program reads, and the binding now clears it before every call.
- **Status:** retired, replaced outside the vendored source
- **Upstream:** Not applicable: each OTS program runs in a fresh process, where the flag starts at 0. Reusing one process is our choice.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P4]`
- **Retired:** 2026-11-06. Mike ruled that a state reset is not portability, so tenforty-0qmf moved it out of the vendored source into the Cython binding. The leak is still upstream: the source witness now asserts it stays present in every tracked year, and fails once a release clears the flag itself, which is the signal to drop that year's binding reset.
- **Replaced by:** `_restore_fresh_process_state` in ots/ots.template.pyx clears every year's `do_all_caps` before each native call (tenforty-0qmf); tests/ots_caps_reset_test.py compares interleaved calls with a fresh process. Since tenforty-pc3e the same function first copies every file-scope variable of the program and of its year's routines back to its initializer, this flag included.
- **History:** Patched into every program's `main` until tenforty-0qmf.

### OTS-P5: Give `getAZStdDedAmt`'s table a Widow(er) row so `status` 5 is in bounds.

- **Patch function:** `patch_az_widow_std_deduction`
- **Class:** memory-safety
- **Scope:** AZ_140, 2023-2025
- **Required matches:** 2023-2025: AZ_140 2 (edits: the resized declaration and the added row)
- **Effect on computed figures:** None on any well-defined input. Every other filing status reads the same row as before. Widow(er) read one element past the end of the array, which is undefined (0.0 on Linux, 1.58e85 on macOS), so it had no conforming figure to change; the added row carries the Head-of-Household amount, which AZ DOR instructions prescribe.
- **Status:** reported-upstream
- **Upstream:** docs/upstream-ots-reports.md report 2, sent 2026-06-08. Acknowledged 2026-06-29. Fixed for 2025 in v23.07.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P5]`
- **History:** Applied by hand in PR #268; made a patch function so regeneration keeps it.

### OTS-P6: Guard `combined_name[comb_len - 2]` in `show_fname_init_or_40` with `comb_len >= 2`.

- **Patch function:** `patch_show_fname_init_or_40`
- **Class:** memory-safety
- **Scope:** OR_40, 2024
- **Required matches:** 2024: OR_40 1 (length guards added)
- **Effect on computed figures:** None on computed figures: the function only splits a name for the printed form. For names of two or more characters the guard is true and nothing changes; shorter names read before the string, which is undefined.
- **Status:** fixed-upstream
- **Upstream:** Not reported: OpenTaxSolver2025_23.06 rewrote the function with length checks, so only the closed 2024 release has it.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P6]`
- **Note:** 2024 only. The 2025 program has the rewritten function, so the patch does not match there.
- **History:** Added in PR #221 with the OR_40 mapping.

### OTS-P7: Cast `malloc` and the `BoxN ? "X" : ""` ternaries to `char*` in Form 6781.

- **Patch function:** `patch_f6781_cpp_compat`
- **Class:** portability
- **Scope:** f6781, 2025
- **Required matches:** 2025: f6781 5 (casts added)
- **Effect on computed figures:** None on any platform: C converts both implicitly; the casts state the same conversions for C++.
- **Status:** active
- **Upstream:** Not applicable: both conversions are valid C. Compiling it as C++ is our choice.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P7]`

### OTS-P8: Translate C99 `restrict` to `__restrict__` (`patch_restrict_keyword`).

- **Patch function:** removed
- **Class:** portability
- **Scope:** taxsolve_routines.c, OpenTaxSolver2025_23.05
- **Required matches:** none (retired) (none: retired)
- **Effect on computed figures:** None: it matched nothing in any tracked tarball once 23.06 replaced 23.05.
- **Status:** retired
- **Upstream:** Not applicable: `restrict` is valid C99.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P8]`
- **Retired:** 2026-11-06. No tracked release uses `restrict`: OpenTaxSolver2025_23.06 dropped it, and removing the patch left ots_amalgamation.cpp unchanged.
- **History:** Added in PR #237 for v23.05's `date_rec_to_str`.

### OTS-P9: Initialise `ret_stat.err` in `ImportReturnData` (`patch_import_status_init`).

- **Patch function:** removed
- **Class:** memory-safety
- **Scope:** taxsolve_routines.c, 2025
- **Required matches:** none (retired) (none: retired)
- **Effect on computed figures:** None: OpenTaxSolver2025_23.06 initialises `ret_stat.err` itself on the line after the declaration, so the patch only added a second, identical assignment.
- **Status:** retired
- **Upstream:** Fixed upstream in OpenTaxSolver2025_23.06; no report needed.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P9]`
- **Retired:** 2026-11-06. Fixed upstream in OpenTaxSolver2025_23.06. Removing the patch deletes only the duplicate assignment from ots_amalgamation.cpp.
- **History:** Added in PR #221.

### OTS-P10: Zero-initialise OR-40's `SchA_L`, whose line 8 is summed but never set.

- **Patch function:** `patch_or_40_sch_a_zero_init`
- **Class:** memory-safety
- **Scope:** OR_40, 2024-2025
- **Required matches:** 2024-2025: OR_40 1 (declarations given `= {0}`)
- **Effect on computed figures:** None where the read was already 0, as on our Linux builds. Schedule OR-A line 9 adds `SchA_L[8]`, which nothing assigns, so line 9 and the Oregon itemized deduction took whatever was on the stack: a 2024 Single $420,000 return deducted $10,000 instead of the $2,745 standard deduction on an Intel macOS build. Line 8 is "Reserved" on the 2024 and 2025 forms, so 0 is the form's own value and every formula is unchanged.
- **Status:** reported-upstream
- **Upstream:** docs/upstream-ots-reports.md report 20; draft, not sent.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P10]`
- **Behavioral witnesses:** `tests/ots_patch_behavior_test.py::test_or_40_sch_a_line_8_is_platform_independent`
- **Witness applies first:** OTS-P6
- **Note:** Built with clang's `-ftrivial-auto-var-init=pattern`, the unpatched program makes the read a NaN and deducts the full line 9 limit; with the patch, pattern and `=zero` builds print the same return. The witness applies OTS-P6 first, because at -O0 the 2024 program otherwise crashes on the empty dependent names before Schedule OR-A.

### OTS-P11: Bound `GrabLineAlloc`'s trailing-space trim at the start of its buffer.

- **Patch function:** `patch_grablinealloc_trim_bound`
- **Class:** memory-safety
- **Scope:** taxsolve_routines.c, 2024
- **Required matches:** 2024: routines 1 (trim loops given `cpos >= 0`)
- **Effect on computed figures:** None on computed figures: the function copies imported text fields only, and amounts are imported by `GrabLineValue`. Wherever the original loop stayed in the buffer the bounded one stops at the same index; an empty field (`" "`) made it read, and possibly write, before the buffer, which is undefined.
- **Status:** reported-upstream
- **Upstream:** docs/upstream-ots-reports.md report 20; draft, not sent.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P11]`
- **Note:** 2024 only: the 2025 import routines were rewritten without the loop. No behavioral witness: the stray byte is a stack neighbour, which `-ftrivial-auto-var-init` does not make a space, so only MemorySanitizer shows the read.

### OTS-P12: Truncate CA-540's printed name fields only when the name is longer than the cut.

- **Patch function:** `patch_ca540_name_truncation_bound`
- **Class:** memory-safety
- **Scope:** CA_540, 2018-2020
- **Required matches:** 2018-2020: CA_540 4 (fixed-index name truncations given `if (strlen(X) > N)`)
- **Effect on computed figures:** None on computed figures: the four names are only printed. `Your1stName[11]`, `YourLastName[15]`, `Spouse1stName[11]` and `SpouseLastName[15]` are cut in place in `GetTextLineF`'s `strdup` of the input line (`strlen + 1` bytes), so a shorter name, including the empty one every tenforty return passes, wrote past the allocation. The guard prevents those writes and leaves the resulting C string unchanged wherever the original write was valid; the writes it skips in bounds (a name of exactly the cut's length, or one `pull_initial` already terminated earlier) were redundant or past the string's terminator.
- **Status:** reported-upstream
- **Upstream:** docs/upstream-ots-reports.md report 21; draft, not sent.
- **Source witnesses:** `tests/ots_patch_registry_test.py::test_source_witness[OTS-P12]`
- **Note:** Found by valgrind memcheck on a musllinux cp314 wheel: 12 errors, "Invalid write of size 1 ... 10 (or 14) bytes after a block of size 1", four per year in taxsolve_CA_540_{2018,2019,2020} main, on every CA return of those years; a sweep of every OTS year and state found no other invalid write. musl's allocator later faulted at interpreter exit when a heap layout put its metadata next to the overrun. No behavioral witness runs in the suite: the write is only observable under valgrind or AddressSanitizer. From 2021 the program no longer reads these names.

<!-- ots-patches:end -->

## Changes that are not patches

`amalgamate.py` also restructures the source without changing any statement
OTS executes, so these are not registered. It:

- wraps each release in a year namespace, and each program in a nested
  namespace;
- inlines `taxsolve_routines.c` once per year, and
  `taxsolve_get_fed_return_data.c` into each AZ program;
- `#undef`s each program's `#define`s at the end of its namespace, so that
  macros do not leak between programs.

## Removed without a registry entry

`patch_sched1a_line29_label` relabelled one printed output line of the 2025
federal program, from `"S1A_20", sched1A_L[20]` to `"S1A_29", sched1A_L[29]`.

- It was neither portability nor memory safety, so it could not be
  registered, and it was removed on 2026-11-06.
- Removing it changes one raw OTS diagnostic output key. The 2025 federal
  program's raw printed output, and so the raw key dictionary `evaluate_form`
  returns, no longer has an `S1A_29` key. Where it was, upstream prints
  `sched1A_L[20]` a second time under `S1A_20`. So the change is not neutral
  for raw OTS output.
- No computed tax amount or mapped tax result changes. `sched1A_L[29]` and
  its use on line 30 are untouched, and no mapped tax input or output in
  `src/` reads the `S1A_20` or `S1A_29` key.
- The upstream slip is still in report 12 of `docs/upstream-ots-reports.md`.
