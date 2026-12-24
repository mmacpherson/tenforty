# -*- coding: utf-8 -*-
# cython: language_level=3
# distutils: language = c++
# cython: c_string_type=unicode, c_string_encoding=utf8


import os
import sys
import tempfile

from libc.stdlib cimport free, malloc

ctypedef int (*f_type)(int, char **)

cimport ots_2024_NJ_1040
cimport ots_2024_US_1040_Sched_E_brokerage_royalties
cimport ots_2024_f8812
cimport ots_2024_f8829
cimport ots_2024_f8959
cimport ots_2024_f8960
cimport ots_2024_f8995
cimport ots_2024_US_1040_Sched_SE
cimport ots_2024_f8606
cimport ots_2024_AZ_140
cimport ots_2024_CA_540
cimport ots_2024_CA_5805
cimport ots_2024_HSA_f8889
cimport ots_2024_MA_1
cimport ots_2024_NC_D400
cimport ots_2024_NY_IT201
cimport ots_2024_OH_IT1040
cimport ots_2024_PA_40
cimport ots_2024_US_1040
cimport ots_2024_US_1040_Sched_C
cimport ots_2024_VA_760
cimport ots_2024_f2210
cimport ots_2024_MI_1040
cimport ots_2024_OR_40
cimport ots_2025_OR_40
cimport ots_2025_MA_1
cimport ots_2025_VA_760
cimport ots_2025_f8812
cimport ots_2025_US_1040_Sched_SE
cimport ots_2025_f8829
cimport ots_2025_CA_5805
cimport ots_2025_f8959
cimport ots_2025_f8960
cimport ots_2025_MI_1040
cimport ots_2025_US_1040
cimport ots_2025_NC_D400
cimport ots_2025_AZ_140
cimport ots_2025_NY_IT201
cimport ots_2025_f8606
cimport ots_2025_HSA_f8889
cimport ots_2025_f6781
cimport ots_2025_US_1040_Sched_E_brokerage_royalties
cimport ots_2025_f8995
cimport ots_2025_CA_540
cimport ots_2025_NJ_1040
cimport ots_2025_f2441
cimport ots_2025_OH_IT1040
cimport ots_2025_f2210
cimport ots_2025_PA_40
cimport ots_2025_US_1040_Sched_C

_OTS_KEY_TO_INDEX = {
    (2024, "NJ_1040"): 0,
    (2024, "US_1040_Sched_E_brokerage_royalties"): 1,
    (2024, "f8812"): 2,
    (2024, "f8829"): 3,
    (2024, "f8959"): 4,
    (2024, "f8960"): 5,
    (2024, "f8995"): 6,
    (2024, "US_1040_Sched_SE"): 7,
    (2024, "f8606"): 8,
    (2024, "AZ_140"): 9,
    (2024, "CA_540"): 10,
    (2024, "CA_5805"): 11,
    (2024, "HSA_f8889"): 12,
    (2024, "MA_1"): 13,
    (2024, "NC_D400"): 14,
    (2024, "NY_IT201"): 15,
    (2024, "OH_IT1040"): 16,
    (2024, "PA_40"): 17,
    (2024, "US_1040"): 18,
    (2024, "US_1040_Sched_C"): 19,
    (2024, "VA_760"): 20,
    (2024, "f2210"): 21,
    (2024, "MI_1040"): 22,
    (2024, "OR_40"): 23,
    (2025, "OR_40"): 24,
    (2025, "MA_1"): 25,
    (2025, "VA_760"): 26,
    (2025, "f8812"): 27,
    (2025, "US_1040_Sched_SE"): 28,
    (2025, "f8829"): 29,
    (2025, "CA_5805"): 30,
    (2025, "f8959"): 31,
    (2025, "f8960"): 32,
    (2025, "MI_1040"): 33,
    (2025, "US_1040"): 34,
    (2025, "NC_D400"): 35,
    (2025, "AZ_140"): 36,
    (2025, "NY_IT201"): 37,
    (2025, "f8606"): 38,
    (2025, "HSA_f8889"): 39,
    (2025, "f6781"): 40,
    (2025, "US_1040_Sched_E_brokerage_royalties"): 41,
    (2025, "f8995"): 42,
    (2025, "CA_540"): 43,
    (2025, "NJ_1040"): 44,
    (2025, "f2441"): 45,
    (2025, "OH_IT1040"): 46,
    (2025, "f2210"): 47,
    (2025, "PA_40"): 48,
    (2025, "US_1040_Sched_C"): 49,
}

cdef f_type _ots_get_function(int index):
    if index == 0:
        return ots_2024_NJ_1040.main
    elif index == 1:
        return ots_2024_US_1040_Sched_E_brokerage_royalties.main
    elif index == 2:
        return ots_2024_f8812.main
    elif index == 3:
        return ots_2024_f8829.main
    elif index == 4:
        return ots_2024_f8959.main
    elif index == 5:
        return ots_2024_f8960.main
    elif index == 6:
        return ots_2024_f8995.main
    elif index == 7:
        return ots_2024_US_1040_Sched_SE.main
    elif index == 8:
        return ots_2024_f8606.main
    elif index == 9:
        return ots_2024_AZ_140.main
    elif index == 10:
        return ots_2024_CA_540.main
    elif index == 11:
        return ots_2024_CA_5805.main
    elif index == 12:
        return ots_2024_HSA_f8889.main
    elif index == 13:
        return ots_2024_MA_1.main
    elif index == 14:
        return ots_2024_NC_D400.main
    elif index == 15:
        return ots_2024_NY_IT201.main
    elif index == 16:
        return ots_2024_OH_IT1040.main
    elif index == 17:
        return ots_2024_PA_40.main
    elif index == 18:
        return ots_2024_US_1040.main
    elif index == 19:
        return ots_2024_US_1040_Sched_C.main
    elif index == 20:
        return ots_2024_VA_760.main
    elif index == 21:
        return ots_2024_f2210.main
    elif index == 22:
        return ots_2024_MI_1040.main
    elif index == 23:
        return ots_2024_OR_40.main
    elif index == 24:
        return ots_2025_OR_40.main
    elif index == 25:
        return ots_2025_MA_1.main
    elif index == 26:
        return ots_2025_VA_760.main
    elif index == 27:
        return ots_2025_f8812.main
    elif index == 28:
        return ots_2025_US_1040_Sched_SE.main
    elif index == 29:
        return ots_2025_f8829.main
    elif index == 30:
        return ots_2025_CA_5805.main
    elif index == 31:
        return ots_2025_f8959.main
    elif index == 32:
        return ots_2025_f8960.main
    elif index == 33:
        return ots_2025_MI_1040.main
    elif index == 34:
        return ots_2025_US_1040.main
    elif index == 35:
        return ots_2025_NC_D400.main
    elif index == 36:
        return ots_2025_AZ_140.main
    elif index == 37:
        return ots_2025_NY_IT201.main
    elif index == 38:
        return ots_2025_f8606.main
    elif index == 39:
        return ots_2025_HSA_f8889.main
    elif index == 40:
        return ots_2025_f6781.main
    elif index == 41:
        return ots_2025_US_1040_Sched_E_brokerage_royalties.main
    elif index == 42:
        return ots_2025_f8995.main
    elif index == 43:
        return ots_2025_CA_540.main
    elif index == 44:
        return ots_2025_NJ_1040.main
    elif index == 45:
        return ots_2025_f2441.main
    elif index == 46:
        return ots_2025_OH_IT1040.main
    elif index == 47:
        return ots_2025_f2210.main
    elif index == 48:
        return ots_2025_PA_40.main
    elif index == 49:
        return ots_2025_US_1040_Sched_C.main
    return NULL

cdef f_type lookup_ots_call(int year, str form):
    cdef tuple key = (year, form)
    if key in _OTS_KEY_TO_INDEX:
        return _ots_get_function(_OTS_KEY_TO_INDEX[key])
    return NULL


# TEMPORARY WORKAROUND for an upstream OTS 2025 defect (docs/upstream-ots-reports.md,
# item 15). The 2025 US 1040 program declares these flags at file scope with a zero
# initializer and sets each to 1 only on a Y answer to its age-65 question; nothing
# sets it back to 0. OTS expects one return per process, so the initializer is the
# reset. tenforty runs many returns in one process, so without this a return
# answering N would inherit an earlier Y and take Schedule 1-A senior deduction
# lines 36a/36b it does not claim. The vendored source is not modified: the binding
# layer restores the fresh-process value before each call. Remove this block (and
# its call below) once an OTS release resets the flags itself;
# tests/ots_age_flag_reset_test.py has a strict-xfail tripwire that flips then.
cdef extern from "ots_amalgamation_from2024.cpp" namespace "OpenTaxSolver2025::taxsolve_US_1040_2025":
    int over65you
    int over65spouse


# NC, OH and PA programs set their year's file-scope `do_all_caps` to 1 so the
# text lines they read come out upper-cased, and nothing sets it back. OTS
# starts each program in a fresh process, where it is 0; tenforty runs every
# program in one process, so a later call that year would upper-case its names
# and the federal-return path OR-40 and Form 8995 read. amalgamate.py lists the
# years whose routines declare the flag; every call clears all of them.
# tests/ots_caps_reset_test.py compares interleaved calls with a fresh process.
cdef extern from "ots_amalgamation_from2024.cpp":
    int do_all_caps_2024 "OpenTaxSolver2024::do_all_caps"
    int do_all_caps_2025 "OpenTaxSolver2025::do_all_caps"


cdef void _restore_fresh_process_state(int year, str form):
    """Reset file-scope OTS state that a fresh process would start at zero."""
    global do_all_caps_2024, do_all_caps_2025
    do_all_caps_2024 = 0
    do_all_caps_2025 = 0
    global over65you, over65spouse
    if year == 2025 and form == "US_1040":
        over65you = 0
        over65spouse = 0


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

    cdef f_type ots_form_function = lookup_ots_call(year, form)
    if ots_form_function is NULL:
        raise ValueError(f"Unknown year/form combination: {year}/{form}")

    cdef bytes program_name = b"ots"
    cdef bytes file_path_bytes
    cdef char** c_argv = NULL
    cdef int result_code

    with tempfile.TemporaryDirectory() as tmpdir:

        # Run federal tax file first as needed.
        if fed_form_text is not None:
            # Write out federal file to hardcoded location.
            ff_path = f"{tmpdir}/fed-form.txt"
            with open(ff_path, "w") as fp:
                print(fed_form_text, file=fp)

            # Update location of fed file in state form.
            form_text= form_text.replace("__FED_FILENAME__", ff_path)

        returnfile = f"{tmpdir}/form.txt"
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
            _restore_fresh_process_state(year, form)
            result_code = ots_form_function(2, c_argv)
            if result_code != 0:
                error_msg = f"OTS returned non-zero exit code: {result_code}"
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
