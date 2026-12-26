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

# Both index maps are C-level module state: Python code cannot rebind or
# change them, so an index read from one is an index this file wrote.
cdef dict _OTS_KEY_TO_INDEX = {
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


def _served_forms():
    """Return the (year, form) keys this module dispatches."""
    return frozenset(_OTS_KEY_TO_INDEX)


cdef int _program_index(int year, str form) except -1:
    index = _OTS_KEY_TO_INDEX.get((year, form))
    if index is None:
        raise ValueError(f"Unknown year/form combination: {year}/{form}")
    return index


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
#include <cstddef>
#include <cstdlib>
#include <cstring>
#include <type_traits>

namespace tenforty_fresh_process {
struct Slot { const char *name; void *live; std::size_t size; unsigned char *fresh; };
struct Program { Slot *slots; std::size_t count; };
#define TENFORTY_SLOT(variable) { #variable, (void *)&(variable), sizeof(variable), 0 }
#define TENFORTY_COPYABLE(variable) \
    static_assert( \
        std::is_trivially_copyable<decltype(variable)>::value, \
        "a byte copy does not restore " #variable)

static Slot slots_2024_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NJ_1040_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NJ_1040_2024::COJ), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NJ_1040_2024::S), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NJ_1040_2024::F) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NJ_1040_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NJ_1040_2024::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NJ_1040_2024::S);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NJ_1040_2024::F);
static Slot slots_2024_US_1040_Sched_E_brokerage_royalties[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_E_brokerage_royalties_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_E_brokerage_royalties_2024::thisversion);
static Slot slots_2024_f8812[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8812_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8812_2024::status) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8812_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8812_2024::status);
static Slot slots_2024_f8829[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8829_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8829_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8829_2024::f_sch_c_imp_defs_size);
static Slot slots_2024_f8959[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8959_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8959_2024::status) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8959_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8959_2024::status);
static Slot slots_2024_f8960[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8960_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8960_2024::thisversion);
static Slot slots_2024_f8995[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f1040i), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f1040_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f1040_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8995_2024::f_sch_c_imp_defs_size);
static Slot slots_2024_US_1040_Sched_SE[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L4a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L4c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L5a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L5b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8d) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L5b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_SE_2024::L8d);
static Slot slots_2024_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f8606::thisversion);
static Slot slots_2024_AZ_140[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::status), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::Your1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::YourLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::your_socsec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::street_address), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::apartment), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::town), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::state), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::zipcode), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_AZ_140_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::status);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::town);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::state);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_AZ_140_2024::thisversion);
static Slot slots_2024_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::status), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::Your1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::YourLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::your_socsec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::street_address), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::apartment), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::town), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::zipcode), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_540_2024::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::status);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::town);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_540_2024::PrelimFedReturn);
static Slot slots_2024_CA_5805[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_sep_single), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_mfj), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_HoH), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::line_11_multiplier), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_CA_5805_2024::line_12_multiplier) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_sep_single);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_mfj);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::thresh_HoH);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::line_11_multiplier);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_CA_5805_2024::line_12_multiplier);
static Slot slots_2024_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_HSA_f8889::thisversion);
static Slot slots_2024_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_MA_1_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_MA_1_2024::thisversion);
static Slot slots_2024_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NC_D400_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NC_D400_2024::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NC_D400_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NC_D400_2024::flat_tax_rate);
static Slot slots_2024_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::A), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::S), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::status), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::statusnames), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Your1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourInitial), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::MailAddress), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::AptNumber), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Town), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::StateName), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Zipcode), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::L47a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::L69a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Dep_info), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_NY_IT201_2024::nDeps) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::A);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::S);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::status);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Town);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::L47a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::L69a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::Dep_info);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_NY_IT201_2024::nDeps);
static Slot slots_2024_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OH_IT1040_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OH_IT1040_2024::thisversion);
static Slot slots_2024_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_PA_40_2024::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_PA_40_2024::Tax_Rate);
static Slot slots_2024_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedA), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedB), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched1), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13d), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13z), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ad), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ae), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ah), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ad), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ae), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ah), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1d), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1e), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1f), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1g), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1h), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L1i), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L2a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L3a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L4a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L5a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L6a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L25a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L25b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L25c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L27a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L27b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::L27c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1a), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1d), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1e), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1f), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1y), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1z), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::S4_60b), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::qcgws), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws2c), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws2g), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::status), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::under65), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::over65), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::dependent), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::localtax), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::homemort), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::adj_code_err), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::adjerrcnt), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::brkpt), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::txrt), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::short_trades), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::long_trades), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::total_sales), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::total_costs), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_2024::total_adjs) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedB);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13d);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched3_13z);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ad);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ae);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD1ah);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ad);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ae);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::SchedD8ah);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1d);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1e);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1f);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1g);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1h);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L1i);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L27a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L27b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::L27c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1a);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1d);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1e);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1f);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1y);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Sched2_1z);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::status);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::under65);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::over65);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::adj_code_err);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::adjerrcnt);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::total_costs);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_2024::total_adjs);
static Slot slots_2024_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_US_1040_Sched_C_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_US_1040_Sched_C_2024::thisversion);
static Slot slots_2024_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_VA_760_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_VA_760_2024::yourDOB), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_VA_760_2024::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_VA_760_2024::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_VA_760_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_VA_760_2024::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_VA_760_2024::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_VA_760_2024::DL);
static Slot slots_2024_f2210[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::BoxA), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::BoxB), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::BoxC), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::BoxD), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::BoxE), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::Num_Days), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::brkpt), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_f2210_2024::txrt) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::BoxE);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::Num_Days);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_f2210_2024::txrt);
static Slot slots_2024_MI_1040[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_MI_1040_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_MI_1040_2024::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_MI_1040_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_MI_1040_2024::flat_tax_rate);
static Slot slots_2024_OR_40[] = { TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::thisversion), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_single_tax_table), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_joint_tax_table), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_single_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_m_sep_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_other_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::status_cfg), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040i), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_single_tax_table);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_joint_tax_table);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_single_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_m_sep_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::or_40_other_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::status_cfg);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2024::taxsolve_OR_40_2024::f1040_imp_defs_size);
static Slot slots_2025_OR_40[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_single_tax_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_joint_tax_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_single_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_m_sep_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_other_fed_sub_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::status_cfg), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040i), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_single_tax_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_joint_tax_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_single_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_m_sep_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::or_40_other_fed_sub_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::status_cfg);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OR_40_2025::f1040_imp_defs_size);
static Slot slots_2025_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_MA_1_2025::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_MA_1_2025::thisversion);
static Slot slots_2025_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::status), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::YourAgeDed), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::SpouseAgeDed), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::yourDOB), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_VA_760_2025::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::status);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::YourAgeDed);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::SpouseAgeDed);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_VA_760_2025::DL);
static Slot slots_2025_f8812[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8812_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8812_2025::status) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8812_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8812_2025::status);
static Slot slots_2025_US_1040_Sched_SE[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L4a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L4c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L5a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L5b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8d) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L5b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025::L8d);
static Slot slots_2025_f8829[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8829_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8829_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8829_2025::f_sch_c_imp_defs_size);
static Slot slots_2025_CA_5805[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_sep_single), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_mfj), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_HoH), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::line_11_multiplier), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_5805_2025::line_12_multiplier) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_sep_single);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_mfj);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::thresh_HoH);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::line_11_multiplier);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_5805_2025::line_12_multiplier);
static Slot slots_2025_f8959[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8959_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8959_2025::status) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8959_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8959_2025::status);
static Slot slots_2025_f8960[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8960_2025::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8960_2025::thisversion);
static Slot slots_2025_MI_1040[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_MI_1040_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_MI_1040_2025::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_MI_1040_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_MI_1040_2025::flat_tax_rate);
static Slot slots_2025_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedA), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedB), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched1), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13d), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13z), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ad), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ae), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ah), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ad), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ae), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ah), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1d), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1e), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1f), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1g), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1h), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L1i), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L2a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L3a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L4a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L5a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L6a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L13b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L25a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L25b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L25c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L27a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L27b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::L27c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1d), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1e), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1f), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1y), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1z), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::S4_60b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::qcgws), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws2c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws2g), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::status), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::under65), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::dependent), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::over65you), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::over65spouse), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::localtax), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::homemort), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::adj_code_err), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::adjerrcnt), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::brkpt), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::txrt), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::short_trades), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::long_trades), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::total_sales), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::total_costs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_2025::total_adjs) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedB);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13d);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched3_13z);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ad);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ae);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD1ah);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ad);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ae);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::SchedD8ah);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1d);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1e);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1f);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1g);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1h);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L1i);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L13b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L27a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L27b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::L27c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1d);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1e);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1f);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1y);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Sched2_1z);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::status);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::under65);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::over65you);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::over65spouse);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::adj_code_err);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::adjerrcnt);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::total_costs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_2025::total_adjs);
static Slot slots_2025_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NC_D400_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NC_D400_2025::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NC_D400_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NC_D400_2025::flat_tax_rate);
static Slot slots_2025_AZ_140[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::status), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::Your1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::YourLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::your_socsec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::street_address), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::apartment), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::town), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::state), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::zipcode), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_AZ_140_2025::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::status);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::town);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::state);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_AZ_140_2025::thisversion);
static Slot slots_2025_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::A), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::S), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::status), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::statusnames), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Your1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourInitial), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::MailAddress), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::AptNumber), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Town), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::StateName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Zipcode), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L47a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L69a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L70a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Dep_info), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NY_IT201_2025::nDeps) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::A);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::S);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::status);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Town);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L47a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L69a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::L70a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::Dep_info);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NY_IT201_2025::nDeps);
static Slot slots_2025_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8606::thisversion);
static Slot slots_2025_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_HSA_f8889::thisversion);
static Slot slots_2025_f6781[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::BoxA), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::BoxB), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::BoxC), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::BoxD), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L1_1256_contracts), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L10_losses), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L12_gains), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L14_mrkmrkt_gains), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::num_L1_1256_contracts), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::num_L10_losses), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::num_L12_gains), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::num_L14_mrkmrkt_gains), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L11a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L11b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L13a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::L13b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::infname), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f6781_2025::outfname) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L1_1256_contracts);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L10_losses);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L12_gains);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L14_mrkmrkt_gains);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::num_L1_1256_contracts);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::num_L10_losses);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::num_L12_gains);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::num_L14_mrkmrkt_gains);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L11a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L11b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L13a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::L13b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::infname);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f6781_2025::outfname);
static Slot slots_2025_US_1040_Sched_E_brokerage_royalties[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_E_brokerage_royalties_2024::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_E_brokerage_royalties_2024::thisversion);
static Slot slots_2025_f8995[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f1040i), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f1040_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f1040_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f8995_2025::f_sch_c_imp_defs_size);
static Slot slots_2025_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::status), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::Your1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::YourLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::your_socsec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::street_address), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::apartment), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::town), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::zipcode), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_CA_540_2025::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::status);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::town);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_CA_540_2025::PrelimFedReturn);
static Slot slots_2025_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NJ_1040_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NJ_1040_2025::COJ), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NJ_1040_2025::S), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_NJ_1040_2025::F) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NJ_1040_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NJ_1040_2025::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NJ_1040_2025::S);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_NJ_1040_2025::F);
static Slot slots_2025_f2441[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::line_8_rate_table), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::CREDIT_ONE_QP), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::CREDIT_TWO_QP), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::BENEFIT_LIMIT), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::BENEFIT_LIMIT_MARRIED_SEP), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::status_cfg), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::f1040i), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::f1040_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse_imp_defs), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::line_8_rate_table);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::CREDIT_ONE_QP);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::CREDIT_TWO_QP);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::BENEFIT_LIMIT);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::BENEFIT_LIMIT_MARRIED_SEP);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::status_cfg);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::f1040_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_yours_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2441_2025::sch_se_spouse_imp_defs_size);
static Slot slots_2025_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_OH_IT1040_2025::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_OH_IT1040_2025::thisversion);
static Slot slots_2025_f2210[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::thisversion), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::BoxA), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::BoxB), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::BoxC), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::BoxD), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::BoxE), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::Num_Days), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::brkpt), TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_f2210_2025::txrt) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::BoxE);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::Num_Days);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_f2210_2025::txrt);
static Slot slots_2025_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_PA_40_2025::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_PA_40_2025::Tax_Rate);
static Slot slots_2025_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2025::taxsolve_US_1040_Sched_C_2025::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2025::taxsolve_US_1040_Sched_C_2025::thisversion);
static Slot slots_2024_routines[] = { TENFORTY_SLOT(OpenTaxSolver2024::L), TENFORTY_SLOT(OpenTaxSolver2024::errmsg), TENFORTY_SLOT(OpenTaxSolver2024::infile), TENFORTY_SLOT(OpenTaxSolver2024::outfile), TENFORTY_SLOT(OpenTaxSolver2024::verbose), TENFORTY_SLOT(OpenTaxSolver2024::notappvalue), TENFORTY_SLOT(OpenTaxSolver2024::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2024::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2024::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2024::value_was_detected), TENFORTY_SLOT(OpenTaxSolver2024::yourDOB), TENFORTY_SLOT(OpenTaxSolver2024::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2024::DL), TENFORTY_SLOT(OpenTaxSolver2024::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2024::writeout_line), TENFORTY_SLOT(OpenTaxSolver2024::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2024::L);
TENFORTY_COPYABLE(OpenTaxSolver2024::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2024::infile);
TENFORTY_COPYABLE(OpenTaxSolver2024::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2024::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2024::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2024::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2024::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2024::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2024::value_was_detected);
TENFORTY_COPYABLE(OpenTaxSolver2024::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2024::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2024::DL);
TENFORTY_COPYABLE(OpenTaxSolver2024::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2024::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2024::pdf_markup_list);
static Slot slots_2025_routines[] = { TENFORTY_SLOT(OpenTaxSolver2025::L), TENFORTY_SLOT(OpenTaxSolver2025::errmsg), TENFORTY_SLOT(OpenTaxSolver2025::infile), TENFORTY_SLOT(OpenTaxSolver2025::outfile), TENFORTY_SLOT(OpenTaxSolver2025::verbose), TENFORTY_SLOT(OpenTaxSolver2025::notappvalue), TENFORTY_SLOT(OpenTaxSolver2025::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2025::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2025::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2025::value_was_detected), TENFORTY_SLOT(OpenTaxSolver2025::yourDOB), TENFORTY_SLOT(OpenTaxSolver2025::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2025::DL), TENFORTY_SLOT(OpenTaxSolver2025::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2025::writeout_line), TENFORTY_SLOT(OpenTaxSolver2025::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2025::L);
TENFORTY_COPYABLE(OpenTaxSolver2025::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2025::infile);
TENFORTY_COPYABLE(OpenTaxSolver2025::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2025::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2025::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2025::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2025::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2025::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2025::value_was_detected);
TENFORTY_COPYABLE(OpenTaxSolver2025::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2025::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2025::DL);
TENFORTY_COPYABLE(OpenTaxSolver2025::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2025::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2025::pdf_markup_list);
static Program programs[] = {
    { slots_2024_NJ_1040, sizeof(slots_2024_NJ_1040) / sizeof(slots_2024_NJ_1040[0]) },
    { slots_2024_US_1040_Sched_E_brokerage_royalties, sizeof(slots_2024_US_1040_Sched_E_brokerage_royalties) / sizeof(slots_2024_US_1040_Sched_E_brokerage_royalties[0]) },
    { slots_2024_f8812, sizeof(slots_2024_f8812) / sizeof(slots_2024_f8812[0]) },
    { slots_2024_f8829, sizeof(slots_2024_f8829) / sizeof(slots_2024_f8829[0]) },
    { slots_2024_f8959, sizeof(slots_2024_f8959) / sizeof(slots_2024_f8959[0]) },
    { slots_2024_f8960, sizeof(slots_2024_f8960) / sizeof(slots_2024_f8960[0]) },
    { slots_2024_f8995, sizeof(slots_2024_f8995) / sizeof(slots_2024_f8995[0]) },
    { slots_2024_US_1040_Sched_SE, sizeof(slots_2024_US_1040_Sched_SE) / sizeof(slots_2024_US_1040_Sched_SE[0]) },
    { slots_2024_f8606, sizeof(slots_2024_f8606) / sizeof(slots_2024_f8606[0]) },
    { slots_2024_AZ_140, sizeof(slots_2024_AZ_140) / sizeof(slots_2024_AZ_140[0]) },
    { slots_2024_CA_540, sizeof(slots_2024_CA_540) / sizeof(slots_2024_CA_540[0]) },
    { slots_2024_CA_5805, sizeof(slots_2024_CA_5805) / sizeof(slots_2024_CA_5805[0]) },
    { slots_2024_HSA_f8889, sizeof(slots_2024_HSA_f8889) / sizeof(slots_2024_HSA_f8889[0]) },
    { slots_2024_MA_1, sizeof(slots_2024_MA_1) / sizeof(slots_2024_MA_1[0]) },
    { slots_2024_NC_D400, sizeof(slots_2024_NC_D400) / sizeof(slots_2024_NC_D400[0]) },
    { slots_2024_NY_IT201, sizeof(slots_2024_NY_IT201) / sizeof(slots_2024_NY_IT201[0]) },
    { slots_2024_OH_IT1040, sizeof(slots_2024_OH_IT1040) / sizeof(slots_2024_OH_IT1040[0]) },
    { slots_2024_PA_40, sizeof(slots_2024_PA_40) / sizeof(slots_2024_PA_40[0]) },
    { slots_2024_US_1040, sizeof(slots_2024_US_1040) / sizeof(slots_2024_US_1040[0]) },
    { slots_2024_US_1040_Sched_C, sizeof(slots_2024_US_1040_Sched_C) / sizeof(slots_2024_US_1040_Sched_C[0]) },
    { slots_2024_VA_760, sizeof(slots_2024_VA_760) / sizeof(slots_2024_VA_760[0]) },
    { slots_2024_f2210, sizeof(slots_2024_f2210) / sizeof(slots_2024_f2210[0]) },
    { slots_2024_MI_1040, sizeof(slots_2024_MI_1040) / sizeof(slots_2024_MI_1040[0]) },
    { slots_2024_OR_40, sizeof(slots_2024_OR_40) / sizeof(slots_2024_OR_40[0]) },
    { slots_2025_OR_40, sizeof(slots_2025_OR_40) / sizeof(slots_2025_OR_40[0]) },
    { slots_2025_MA_1, sizeof(slots_2025_MA_1) / sizeof(slots_2025_MA_1[0]) },
    { slots_2025_VA_760, sizeof(slots_2025_VA_760) / sizeof(slots_2025_VA_760[0]) },
    { slots_2025_f8812, sizeof(slots_2025_f8812) / sizeof(slots_2025_f8812[0]) },
    { slots_2025_US_1040_Sched_SE, sizeof(slots_2025_US_1040_Sched_SE) / sizeof(slots_2025_US_1040_Sched_SE[0]) },
    { slots_2025_f8829, sizeof(slots_2025_f8829) / sizeof(slots_2025_f8829[0]) },
    { slots_2025_CA_5805, sizeof(slots_2025_CA_5805) / sizeof(slots_2025_CA_5805[0]) },
    { slots_2025_f8959, sizeof(slots_2025_f8959) / sizeof(slots_2025_f8959[0]) },
    { slots_2025_f8960, sizeof(slots_2025_f8960) / sizeof(slots_2025_f8960[0]) },
    { slots_2025_MI_1040, sizeof(slots_2025_MI_1040) / sizeof(slots_2025_MI_1040[0]) },
    { slots_2025_US_1040, sizeof(slots_2025_US_1040) / sizeof(slots_2025_US_1040[0]) },
    { slots_2025_NC_D400, sizeof(slots_2025_NC_D400) / sizeof(slots_2025_NC_D400[0]) },
    { slots_2025_AZ_140, sizeof(slots_2025_AZ_140) / sizeof(slots_2025_AZ_140[0]) },
    { slots_2025_NY_IT201, sizeof(slots_2025_NY_IT201) / sizeof(slots_2025_NY_IT201[0]) },
    { slots_2025_f8606, sizeof(slots_2025_f8606) / sizeof(slots_2025_f8606[0]) },
    { slots_2025_HSA_f8889, sizeof(slots_2025_HSA_f8889) / sizeof(slots_2025_HSA_f8889[0]) },
    { slots_2025_f6781, sizeof(slots_2025_f6781) / sizeof(slots_2025_f6781[0]) },
    { slots_2025_US_1040_Sched_E_brokerage_royalties, sizeof(slots_2025_US_1040_Sched_E_brokerage_royalties) / sizeof(slots_2025_US_1040_Sched_E_brokerage_royalties[0]) },
    { slots_2025_f8995, sizeof(slots_2025_f8995) / sizeof(slots_2025_f8995[0]) },
    { slots_2025_CA_540, sizeof(slots_2025_CA_540) / sizeof(slots_2025_CA_540[0]) },
    { slots_2025_NJ_1040, sizeof(slots_2025_NJ_1040) / sizeof(slots_2025_NJ_1040[0]) },
    { slots_2025_f2441, sizeof(slots_2025_f2441) / sizeof(slots_2025_f2441[0]) },
    { slots_2025_OH_IT1040, sizeof(slots_2025_OH_IT1040) / sizeof(slots_2025_OH_IT1040[0]) },
    { slots_2025_f2210, sizeof(slots_2025_f2210) / sizeof(slots_2025_f2210[0]) },
    { slots_2025_PA_40, sizeof(slots_2025_PA_40) / sizeof(slots_2025_PA_40[0]) },
    { slots_2025_US_1040_Sched_C, sizeof(slots_2025_US_1040_Sched_C) / sizeof(slots_2025_US_1040_Sched_C[0]) },
    { slots_2024_routines, sizeof(slots_2024_routines) / sizeof(slots_2024_routines[0]) },
    { slots_2025_routines, sizeof(slots_2025_routines) / sizeof(slots_2025_routines[0]) },
};
#undef TENFORTY_SLOT
#undef TENFORTY_COPYABLE

static std::size_t program_count(void) { return sizeof(programs) / sizeof(programs[0]); }

static bool has_program(int program) {
    return program >= 0 && (std::size_t)program < program_count();
}

static bool has_slot(int program, std::size_t slot) {
    return has_program(program) && slot < programs[program].count;
}

static int snapshot(void) {
    for (std::size_t p = 0; p < program_count(); p++) {
        for (std::size_t s = 0; s < programs[p].count; s++) {
            Slot &slot = programs[p].slots[s];
            slot.fresh = (unsigned char *)std::malloc(slot.size);
            if (slot.fresh == 0) return 0;
            std::memcpy(slot.fresh, slot.live, slot.size);
        }
    }
    return 1;
}

static void restore(int program) {
    if (!has_program(program)) return;
    for (std::size_t s = 0; s < programs[program].count; s++) {
        Slot &slot = programs[program].slots[s];
        std::memcpy(slot.live, slot.fresh, slot.size);
    }
}

static std::size_t slot_count(int program) {
    return has_program(program) ? programs[program].count : 0;
}

static const char *slot_name(int program, std::size_t slot) {
    return has_slot(program, slot) ? programs[program].slots[slot].name : "";
}

static int slot_changed(int program, std::size_t slot) {
    if (!has_slot(program, slot)) return 0;
    Slot &entry = programs[program].slots[slot];
    return std::memcmp(entry.live, entry.fresh, entry.size) != 0;
}
}

    """
    int _fresh_state_snapshot "tenforty_fresh_process::snapshot"()
    size_t _fresh_state_program_count "tenforty_fresh_process::program_count"()
    void _fresh_state_restore "tenforty_fresh_process::restore"(int program)
    size_t _fresh_state_slot_count "tenforty_fresh_process::slot_count"(int program)
    const char *_fresh_state_slot_name "tenforty_fresh_process::slot_name"(int program, size_t slot)
    int _fresh_state_slot_changed "tenforty_fresh_process::slot_changed"(int program, size_t slot)

cdef dict _OTS_ROUTINES_INDEX = {
    2024: 50,
    2025: 51,
}

if not _fresh_state_snapshot():
    raise MemoryError()


cdef int _routines_index(int year) except -1:
    index = _OTS_ROUTINES_INDEX.get(year)
    if index is None:
        raise ValueError(f"No OTS routines for year: {year}")
    return index


cdef int _checked_program(int program) except -1:
    """Return the index, or raise before any native table is read with it."""
    if program < 0 or <size_t>program >= _fresh_state_program_count():
        raise IndexError(f"OTS program index out of range: {program}")
    return program


cdef void _restore_fresh_process_state(int year, str form, int program, int routines):
    """Put the program's file-scope OTS state back as a fresh process has it.

    ``program`` and ``routines`` have been through ``_checked_program``.
    """
    _fresh_state_restore(program)
    _fresh_state_restore(routines)
    global do_all_caps_2024, do_all_caps_2025
    do_all_caps_2024 = 0
    do_all_caps_2025 = 0
    global over65you, over65spouse
    if year == 2025 and form == "US_1040":
        over65you = 0
        over65spouse = 0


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
            _restore_fresh_process_state(year, form, program, routines)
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
