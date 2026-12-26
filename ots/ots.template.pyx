# -*- coding: utf-8 -*-
# cython: language_level=3
# distutils: language = c++
# cython: c_string_type=unicode, c_string_encoding=utf8


import os
import sys
import tempfile

from libc.stdlib cimport free, malloc

ctypedef int (*f_type)(int, char **)

{CIMPORTS}

# Both index maps are C-level module state: Python code cannot rebind or
# change them, so an index read from one is an index this file wrote.
cdef dict _OTS_KEY_TO_INDEX = {{
{LOOKUP_DICT_KEYS}
}}

cdef f_type _ots_get_function(int index):
{LOOKUP_SWITCH}
    return NULL


def _served_forms():
    """Return the (year, form) keys this module dispatches."""
    return frozenset(_OTS_KEY_TO_INDEX)


cdef int _program_index(int year, str form) except -1:
    index = _OTS_KEY_TO_INDEX.get((year, form))
    if index is None:
        raise ValueError(f"Unknown year/form combination: {{year}}/{{form}}")
    return index


{AGE_FLAG_EXTERNS}

# NC, OH and PA programs set their year's file-scope `do_all_caps` to 1 so the
# text lines they read come out upper-cased, and nothing sets it back. OTS
# starts each program in a fresh process, where it is 0; tenforty runs every
# program in one process, so a later call that year would upper-case its names
# and the federal-return path OR-40 and Form 8995 read. amalgamate.py lists the
# years whose routines declare the flag; every call clears all of them.
# tests/ots_caps_reset_test.py compares interleaved calls with a fresh process.
{CAPS_FLAG_EXTERNS}


# OTS ships each form as its own program and runs one return per process, so
# the initializers of its file-scope variables are the only reset it has.
# tenforty runs every return in one process. Without a restore, a return
# inherits whatever an earlier one left behind: `Do_SDTW`, which a raw
# `Collectibles` or `D19` entry sets, moved a later return's 2018 and 2019 AMT
# off zero. The vendored source is not modified. amalgamate.py lists every
# mutable file-scope variable of every program and of each year's shared
# routines; the code below copies them once, when this module is imported and
# no program has run, and `_restore_fresh_process_state` copies them back for
# the program about to run and its year's routines.
# tests/ots_fresh_process_state_test.py compares interleaved calls with a
# fresh process, and tests/ots_file_scope_state_test.py checks the list against
# the tracked source.
cdef extern from *:
    """
{FRESH_STATE_CODE}
    """
    int _fresh_state_snapshot "tenforty_fresh_process::snapshot"()
    size_t _fresh_state_program_count "tenforty_fresh_process::program_count"()
    void _fresh_state_restore "tenforty_fresh_process::restore"(int program)
    size_t _fresh_state_slot_count "tenforty_fresh_process::slot_count"(int program)
    const char *_fresh_state_slot_name "tenforty_fresh_process::slot_name"(int program, size_t slot)
    int _fresh_state_slot_changed "tenforty_fresh_process::slot_changed"(int program, size_t slot)

cdef dict _OTS_ROUTINES_INDEX = {{
{FRESH_STATE_ROUTINES}
}}

if not _fresh_state_snapshot():
    raise MemoryError()


cdef int _routines_index(int year) except -1:
    index = _OTS_ROUTINES_INDEX.get(year)
    if index is None:
        raise ValueError(f"No OTS routines for year: {{year}}")
    return index


cdef int _checked_program(int program) except -1:
    """Return the index, or raise before any native table is read with it."""
    if program < 0 or <size_t>program >= _fresh_state_program_count():
        raise IndexError(f"OTS program index out of range: {{program}}")
    return program


cdef void _restore_fresh_process_state(int year, str form, int program, int routines):
    """Put the program's file-scope OTS state back as a fresh process has it.

    ``program`` and ``routines`` have been through ``_checked_program``.
    """
    _fresh_state_restore(program)
    _fresh_state_restore(routines)
{FRESH_PROCESS_RESETS}


def _changed_file_scope_state(year, form):
    """Name the file-scope OTS variables the program's last run left changed.

    Covers the program and its year's shared routines. A diagnostic for the
    tests and for surveying what OTS leaves behind; nothing computes from it.
    """
    cdef int program
    cdef size_t slot
    cdef int form_program = _checked_program(_program_index(year, form))
    cdef int routines = _checked_program(_routines_index(year))
    changed = []
    for program in (form_program, routines):
        for slot in range(_fresh_state_slot_count(program)):
            if _fresh_state_slot_changed(program, slot):
                changed.append(_fresh_state_slot_name(program, slot))
    return changed


def _evaluate_form(year, form, form_text, fed_form_text=None, on_error="raise"):
    """Evaluate an OTS tax form given year, form, and form content.

    year: int
    form: str
    form_text: str
    fed_file: str | None
    on_error: str - "raise", "warn", or "ignore"

    Returns completed form as str.

    Validation of year, form, form_text is not done here, but in
    `tenforty.evaluate_form`, because it's more conveniently outside the cython
    context.
    """
    import warnings

    cdef int program = _checked_program(_program_index(year, form))
    cdef int routines = _checked_program(_routines_index(year))
    cdef f_type ots_form_function = _ots_get_function(program)
    if ots_form_function is NULL:
        raise ValueError(f"Unknown year/form combination: {{year}}/{{form}}")

    cdef bytes program_name = b"ots"
    cdef bytes file_path_bytes
    cdef char** c_argv = NULL
    cdef int result_code

    with tempfile.TemporaryDirectory() as tmpdir:

        # Run federal tax file first as needed.
        if fed_form_text is not None:
            # Write out federal file to hardcoded location.
            ff_path = f"{{tmpdir}}/fed-form.txt"
            with open(ff_path, "w") as fp:
                print(fed_form_text, file=fp)

            # Update location of fed file in state form.
            form_text= form_text.replace("{FED_FILENAME}", ff_path)

        returnfile = f"{{tmpdir}}/form.txt"
        with open(returnfile, "w") as fp:
            print(form_text, file=fp)

        file_path_bytes = returnfile.encode('utf-8')
        c_argv = <char**>malloc(sizeof(char*) * 3)  # +1 for NULL terminator
        if c_argv is NULL:
            raise MemoryError()
        try:
            c_argv[0] = program_name
            c_argv[1] = file_path_bytes
            c_argv[2] = NULL  # NULL-terminate argv
            _restore_fresh_process_state(year, form, program, routines)
            result_code = ots_form_function(2, c_argv)
            if result_code != 0:
                error_msg = f"OTS returned non-zero exit code: {{result_code}}"
                if on_error == "raise":
                    from tenforty.models import OTSError
                    raise OTSError(result_code, year, form, error_msg)
                elif on_error == "warn":
                    warnings.warn(error_msg, RuntimeWarning)
        finally:
            free(c_argv)

        # OTS generates an output file based on the name of the input file.
        returnfile_completed = returnfile.replace(".txt", "_out.txt")
        with open(returnfile_completed) as fp:
            result = fp.read()

    return result
