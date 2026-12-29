# -*- coding: utf-8 -*-
# cython: language_level=3
# distutils: language = c++
# cython: c_string_type=unicode, c_string_encoding=utf8


import os
import sys
import tempfile

from libc.stdlib cimport free, malloc

ctypedef int (*f_type)(int, char **)

cimport ots_2018_MA_1
cimport ots_2018_US_1040_Sched_C
cimport ots_2018_VA_760
cimport ots_2018_OH_IT1040
cimport ots_2018_CA_540
cimport ots_2018_NJ_1040
cimport ots_2018_PA_40
cimport ots_2018_US_1040
cimport ots_2018_NY_IT201
cimport ots_2018_NC_D400
cimport ots_2019_MA_1
cimport ots_2019_NY_IT201
cimport ots_2019_US_1040_Sched_C
cimport ots_2019_VA_760
cimport ots_2019_OH_IT1040
cimport ots_2019_PA_40
cimport ots_2019_US_1040
cimport ots_2019_NJ_1040
cimport ots_2019_NC_D400
cimport ots_2019_CA_540
cimport ots_2020_OH_IT1040
cimport ots_2020_NC_D400
cimport ots_2020_US_1040
cimport ots_2020_NY_IT201
cimport ots_2020_HSA_f8889
cimport ots_2020_MA_1
cimport ots_2020_VA_760
cimport ots_2020_f8606
cimport ots_2020_NJ_1040
cimport ots_2020_US_1040_Sched_C
cimport ots_2020_PA_40
cimport ots_2020_CA_540
cimport ots_2021_NJ_1040
cimport ots_2021_US_1040_Sched_SE
cimport ots_2021_f8606
cimport ots_2021_CA_540
cimport ots_2021_HSA_f8889
cimport ots_2021_MA_1
cimport ots_2021_NC_D400
cimport ots_2021_NY_IT201
cimport ots_2021_OH_IT1040
cimport ots_2021_PA_40
cimport ots_2021_US_1040
cimport ots_2021_US_1040_Sched_C
cimport ots_2021_VA_760
cimport ots_2021_CA_5805
cimport ots_2021_f2210
cimport ots_2021_f8960
cimport ots_2021_f8959
cimport ots_2022_HSA_f8889
cimport ots_2022_MA_1
cimport ots_2022_NJ_1040
cimport ots_2022_f8959
cimport ots_2022_f8960
cimport ots_2022_f8606
cimport ots_2022_CA_540
cimport ots_2022_CA_5805
cimport ots_2022_NC_D400
cimport ots_2022_NY_IT201
cimport ots_2022_OH_IT1040
cimport ots_2022_PA_40
cimport ots_2022_US_1040
cimport ots_2022_US_1040_Sched_C
cimport ots_2022_US_1040_Sched_SE
cimport ots_2022_VA_760
cimport ots_2022_f2210
cimport ots_2022_f8829
cimport ots_2022_f8995
cimport ots_2023_NJ_1040
cimport ots_2023_US_1040_Sched_C
cimport ots_2023_f8829
cimport ots_2023_f8959
cimport ots_2023_f8960
cimport ots_2023_f8995
cimport ots_2023_f8606
cimport ots_2023_CA_540
cimport ots_2023_HSA_f8889
cimport ots_2023_MA_1
cimport ots_2023_NC_D400
cimport ots_2023_NY_IT201
cimport ots_2023_OH_IT1040
cimport ots_2023_PA_40
cimport ots_2023_US_1040
cimport ots_2023_US_1040_Sched_SE
cimport ots_2023_VA_760
cimport ots_2023_f2210
cimport ots_2023_AZ_140
cimport ots_2023_US_1040_Sched_E_brokerage_royalties
cimport ots_2023_CA_5805
cimport ots_2023_f8812

# Both index maps are C-level module state: Python code cannot rebind or
# change them, so an index read from one is an index this file wrote.
cdef dict _OTS_KEY_TO_INDEX = {
    (2018, "MA_1"): 0,
    (2018, "US_1040_Sched_C"): 1,
    (2018, "VA_760"): 2,
    (2018, "OH_IT1040"): 3,
    (2018, "CA_540"): 4,
    (2018, "NJ_1040"): 5,
    (2018, "PA_40"): 6,
    (2018, "US_1040"): 7,
    (2018, "NY_IT201"): 8,
    (2018, "NC_D400"): 9,
    (2019, "MA_1"): 10,
    (2019, "NY_IT201"): 11,
    (2019, "US_1040_Sched_C"): 12,
    (2019, "VA_760"): 13,
    (2019, "OH_IT1040"): 14,
    (2019, "PA_40"): 15,
    (2019, "US_1040"): 16,
    (2019, "NJ_1040"): 17,
    (2019, "NC_D400"): 18,
    (2019, "CA_540"): 19,
    (2020, "OH_IT1040"): 20,
    (2020, "NC_D400"): 21,
    (2020, "US_1040"): 22,
    (2020, "NY_IT201"): 23,
    (2020, "HSA_f8889"): 24,
    (2020, "MA_1"): 25,
    (2020, "VA_760"): 26,
    (2020, "f8606"): 27,
    (2020, "NJ_1040"): 28,
    (2020, "US_1040_Sched_C"): 29,
    (2020, "PA_40"): 30,
    (2020, "CA_540"): 31,
    (2021, "NJ_1040"): 32,
    (2021, "US_1040_Sched_SE"): 33,
    (2021, "f8606"): 34,
    (2021, "CA_540"): 35,
    (2021, "HSA_f8889"): 36,
    (2021, "MA_1"): 37,
    (2021, "NC_D400"): 38,
    (2021, "NY_IT201"): 39,
    (2021, "OH_IT1040"): 40,
    (2021, "PA_40"): 41,
    (2021, "US_1040"): 42,
    (2021, "US_1040_Sched_C"): 43,
    (2021, "VA_760"): 44,
    (2021, "CA_5805"): 45,
    (2021, "f2210"): 46,
    (2021, "f8960"): 47,
    (2021, "f8959"): 48,
    (2022, "HSA_f8889"): 49,
    (2022, "MA_1"): 50,
    (2022, "NJ_1040"): 51,
    (2022, "f8959"): 52,
    (2022, "f8960"): 53,
    (2022, "f8606"): 54,
    (2022, "CA_540"): 55,
    (2022, "CA_5805"): 56,
    (2022, "NC_D400"): 57,
    (2022, "NY_IT201"): 58,
    (2022, "OH_IT1040"): 59,
    (2022, "PA_40"): 60,
    (2022, "US_1040"): 61,
    (2022, "US_1040_Sched_C"): 62,
    (2022, "US_1040_Sched_SE"): 63,
    (2022, "VA_760"): 64,
    (2022, "f2210"): 65,
    (2022, "f8829"): 66,
    (2022, "f8995"): 67,
    (2023, "NJ_1040"): 68,
    (2023, "US_1040_Sched_C"): 69,
    (2023, "f8829"): 70,
    (2023, "f8959"): 71,
    (2023, "f8960"): 72,
    (2023, "f8995"): 73,
    (2023, "f8606"): 74,
    (2023, "CA_540"): 75,
    (2023, "HSA_f8889"): 76,
    (2023, "MA_1"): 77,
    (2023, "NC_D400"): 78,
    (2023, "NY_IT201"): 79,
    (2023, "OH_IT1040"): 80,
    (2023, "PA_40"): 81,
    (2023, "US_1040"): 82,
    (2023, "US_1040_Sched_SE"): 83,
    (2023, "VA_760"): 84,
    (2023, "f2210"): 85,
    (2023, "AZ_140"): 86,
    (2023, "US_1040_Sched_E_brokerage_royalties"): 87,
    (2023, "CA_5805"): 88,
    (2023, "f8812"): 89,
}

cdef f_type _ots_get_function(int index):
    if index == 0:
        return ots_2018_MA_1.main
    elif index == 1:
        return ots_2018_US_1040_Sched_C.main
    elif index == 2:
        return ots_2018_VA_760.main
    elif index == 3:
        return ots_2018_OH_IT1040.main
    elif index == 4:
        return ots_2018_CA_540.main
    elif index == 5:
        return ots_2018_NJ_1040.main
    elif index == 6:
        return ots_2018_PA_40.main
    elif index == 7:
        return ots_2018_US_1040.main
    elif index == 8:
        return ots_2018_NY_IT201.main
    elif index == 9:
        return ots_2018_NC_D400.main
    elif index == 10:
        return ots_2019_MA_1.main
    elif index == 11:
        return ots_2019_NY_IT201.main
    elif index == 12:
        return ots_2019_US_1040_Sched_C.main
    elif index == 13:
        return ots_2019_VA_760.main
    elif index == 14:
        return ots_2019_OH_IT1040.main
    elif index == 15:
        return ots_2019_PA_40.main
    elif index == 16:
        return ots_2019_US_1040.main
    elif index == 17:
        return ots_2019_NJ_1040.main
    elif index == 18:
        return ots_2019_NC_D400.main
    elif index == 19:
        return ots_2019_CA_540.main
    elif index == 20:
        return ots_2020_OH_IT1040.main
    elif index == 21:
        return ots_2020_NC_D400.main
    elif index == 22:
        return ots_2020_US_1040.main
    elif index == 23:
        return ots_2020_NY_IT201.main
    elif index == 24:
        return ots_2020_HSA_f8889.main
    elif index == 25:
        return ots_2020_MA_1.main
    elif index == 26:
        return ots_2020_VA_760.main
    elif index == 27:
        return ots_2020_f8606.main
    elif index == 28:
        return ots_2020_NJ_1040.main
    elif index == 29:
        return ots_2020_US_1040_Sched_C.main
    elif index == 30:
        return ots_2020_PA_40.main
    elif index == 31:
        return ots_2020_CA_540.main
    elif index == 32:
        return ots_2021_NJ_1040.main
    elif index == 33:
        return ots_2021_US_1040_Sched_SE.main
    elif index == 34:
        return ots_2021_f8606.main
    elif index == 35:
        return ots_2021_CA_540.main
    elif index == 36:
        return ots_2021_HSA_f8889.main
    elif index == 37:
        return ots_2021_MA_1.main
    elif index == 38:
        return ots_2021_NC_D400.main
    elif index == 39:
        return ots_2021_NY_IT201.main
    elif index == 40:
        return ots_2021_OH_IT1040.main
    elif index == 41:
        return ots_2021_PA_40.main
    elif index == 42:
        return ots_2021_US_1040.main
    elif index == 43:
        return ots_2021_US_1040_Sched_C.main
    elif index == 44:
        return ots_2021_VA_760.main
    elif index == 45:
        return ots_2021_CA_5805.main
    elif index == 46:
        return ots_2021_f2210.main
    elif index == 47:
        return ots_2021_f8960.main
    elif index == 48:
        return ots_2021_f8959.main
    elif index == 49:
        return ots_2022_HSA_f8889.main
    elif index == 50:
        return ots_2022_MA_1.main
    elif index == 51:
        return ots_2022_NJ_1040.main
    elif index == 52:
        return ots_2022_f8959.main
    elif index == 53:
        return ots_2022_f8960.main
    elif index == 54:
        return ots_2022_f8606.main
    elif index == 55:
        return ots_2022_CA_540.main
    elif index == 56:
        return ots_2022_CA_5805.main
    elif index == 57:
        return ots_2022_NC_D400.main
    elif index == 58:
        return ots_2022_NY_IT201.main
    elif index == 59:
        return ots_2022_OH_IT1040.main
    elif index == 60:
        return ots_2022_PA_40.main
    elif index == 61:
        return ots_2022_US_1040.main
    elif index == 62:
        return ots_2022_US_1040_Sched_C.main
    elif index == 63:
        return ots_2022_US_1040_Sched_SE.main
    elif index == 64:
        return ots_2022_VA_760.main
    elif index == 65:
        return ots_2022_f2210.main
    elif index == 66:
        return ots_2022_f8829.main
    elif index == 67:
        return ots_2022_f8995.main
    elif index == 68:
        return ots_2023_NJ_1040.main
    elif index == 69:
        return ots_2023_US_1040_Sched_C.main
    elif index == 70:
        return ots_2023_f8829.main
    elif index == 71:
        return ots_2023_f8959.main
    elif index == 72:
        return ots_2023_f8960.main
    elif index == 73:
        return ots_2023_f8995.main
    elif index == 74:
        return ots_2023_f8606.main
    elif index == 75:
        return ots_2023_CA_540.main
    elif index == 76:
        return ots_2023_HSA_f8889.main
    elif index == 77:
        return ots_2023_MA_1.main
    elif index == 78:
        return ots_2023_NC_D400.main
    elif index == 79:
        return ots_2023_NY_IT201.main
    elif index == 80:
        return ots_2023_OH_IT1040.main
    elif index == 81:
        return ots_2023_PA_40.main
    elif index == 82:
        return ots_2023_US_1040.main
    elif index == 83:
        return ots_2023_US_1040_Sched_SE.main
    elif index == 84:
        return ots_2023_VA_760.main
    elif index == 85:
        return ots_2023_f2210.main
    elif index == 86:
        return ots_2023_AZ_140.main
    elif index == 87:
        return ots_2023_US_1040_Sched_E_brokerage_royalties.main
    elif index == 88:
        return ots_2023_CA_5805.main
    elif index == 89:
        return ots_2023_f8812.main
    return NULL


def _served_forms():
    """Return the (year, form) keys this module dispatches."""
    return frozenset(_OTS_KEY_TO_INDEX)


cdef int _program_index(int year, str form) except -1:
    index = _OTS_KEY_TO_INDEX.get((year, form))
    if index is None:
        raise ValueError(f"Unknown year/form combination: {year}/{form}")
    return index




# NC, OH and PA programs set their year's file-scope `do_all_caps` to 1 so the
# text lines they read come out upper-cased, and nothing sets it back. OTS
# starts each program in a fresh process, where it is 0; tenforty runs every
# program in one process, so a later call that year would upper-case its names
# and the federal-return path OR-40 and Form 8995 read. amalgamate.py lists the
# years whose routines declare the flag; every call clears all of them.
# tests/ots_caps_reset_test.py compares interleaved calls with a fresh process.
cdef extern from "ots_amalgamation.cpp":
    int do_all_caps_2018 "OpenTaxSolver2018::do_all_caps"
    int do_all_caps_2019 "OpenTaxSolver2019::do_all_caps"
    int do_all_caps_2020 "OpenTaxSolver2020::do_all_caps"
    int do_all_caps_2021 "OpenTaxSolver2021::do_all_caps"
    int do_all_caps_2022 "OpenTaxSolver2022::do_all_caps"
    int do_all_caps_2023 "OpenTaxSolver2023::do_all_caps"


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

static Slot slots_2018_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_MA_1_2018::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_MA_1_2018::thisversion);
static Slot slots_2018_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_Sched_C_2018::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_Sched_C_2018::thisversion);
static Slot slots_2018_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_VA_760_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_VA_760_2018::yourDOB), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_VA_760_2018::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_VA_760_2018::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_VA_760_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_VA_760_2018::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_VA_760_2018::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_VA_760_2018::DL);
static Slot slots_2018_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_OH_IT1040_2018::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_OH_IT1040_2018::thisversion);
static Slot slots_2018_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::status), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_CA_540_2018::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::status);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_CA_540_2018::PrelimFedReturn);
static Slot slots_2018_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NJ_1040_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NJ_1040_2018::A), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NJ_1040_2018::S), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NJ_1040_2018::E) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NJ_1040_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NJ_1040_2018::A);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NJ_1040_2018::S);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NJ_1040_2018::E);
static Slot slots_2018_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_PA_40_2018::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_PA_40_2018::Tax_Rate);
static Slot slots_2018_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::SchedA), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::SchedD), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched1), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched2), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched3), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched4), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched5), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L2a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L3a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L4a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L5a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L11a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::S4_60b), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::qcgws6), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::qcgws7), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws2c), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws2g), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::status), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::under65), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::over65), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::dependent), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L17a), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L17b), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::L17c), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::brkpt), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::txrt), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::short_trades), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::long_trades), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::total_sales), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_US_1040_2018::total_costs) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched4);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Sched5);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L11a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::qcgws6);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::qcgws7);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::status);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::under65);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::over65);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L17a);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L17b);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::L17c);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_US_1040_2018::total_costs);
static Slot slots_2018_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::A), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::S), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::status), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::statusnames), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Your1stName), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourLastName), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourInitial), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::MailAddress), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::AptNumber), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Town), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::StateName), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Zipcode), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NY_IT201_2018::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::A);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::S);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::status);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Town);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NY_IT201_2018::PrelimFedReturn);
static Slot slots_2018_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NC_D400_2018::thisversion), TENFORTY_SLOT(OpenTaxSolver2018::taxsolve_NC_D400_2018::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NC_D400_2018::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2018::taxsolve_NC_D400_2018::flat_tax_rate);
static Slot slots_2019_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_MA_1_2019::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_MA_1_2019::thisversion);
static Slot slots_2019_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::A), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::S), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::status), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::statusnames), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Your1stName), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourLastName), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourInitial), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::MailAddress), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::AptNumber), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Town), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::StateName), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Zipcode), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NY_IT201_2019::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::A);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::S);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::status);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Town);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NY_IT201_2019::PrelimFedReturn);
static Slot slots_2019_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_Sched_C_2019::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_Sched_C_2019::thisversion);
static Slot slots_2019_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_VA_760_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_VA_760_2019::yourDOB), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_VA_760_2019::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_VA_760_2019::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_VA_760_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_VA_760_2019::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_VA_760_2019::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_VA_760_2019::DL);
static Slot slots_2019_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_OH_IT1040_2019::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_OH_IT1040_2019::thisversion);
static Slot slots_2019_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_PA_40_2019::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_PA_40_2019::Tax_Rate);
static Slot slots_2019_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::SchedA), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::SchedD), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched1), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched2), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched3), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L2a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L3a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L4a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L4b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L4c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L4d), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L5a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L11a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L12a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L13a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::S4_60b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::qcgws6), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::qcgws7), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws2c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws2g), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::status), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::under65), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::over65), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::dependent), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L18a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L18b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L18c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::L18d), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::brkpt), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::txrt), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::short_trades), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::long_trades), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::total_sales), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_US_1040_2019::total_costs) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L4b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L4d);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L11a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L12a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L13a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::qcgws6);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::qcgws7);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::status);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::under65);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::over65);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L18a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L18b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L18c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::L18d);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_US_1040_2019::total_costs);
static Slot slots_2019_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NJ_1040_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NJ_1040_2019::COJ), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NJ_1040_2019::S), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NJ_1040_2019::F) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NJ_1040_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NJ_1040_2019::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NJ_1040_2019::S);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NJ_1040_2019::F);
static Slot slots_2019_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NC_D400_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_NC_D400_2019::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NC_D400_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_NC_D400_2019::flat_tax_rate);
static Slot slots_2019_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::thisversion), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::status), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2019::taxsolve_CA_540_2019::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::status);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2019::taxsolve_CA_540_2019::PrelimFedReturn);
static Slot slots_2020_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_OH_IT1040_2020::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_OH_IT1040_2020::thisversion);
static Slot slots_2020_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NC_D400_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NC_D400_2020::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NC_D400_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NC_D400_2020::flat_tax_rate);
static Slot slots_2020_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::SchedA), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::SchedD), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched1), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched2), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12d), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12e), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L2a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L3a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L4a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L5a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L6a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L10a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L10b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L11a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L12a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L25a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L25b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::L25c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::S4_60b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::qcgws), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws2c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws2g), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::status), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::under65), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::over65), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::dependent), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::localtax), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::homemort), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::brkpt), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::txrt), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::short_trades), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::long_trades), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::total_sales), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_2020::total_costs) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12d);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Sched3_12e);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L10a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L10b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L11a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L12a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::status);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::under65);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::over65);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_2020::total_costs);
static Slot slots_2020_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::A), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::S), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::status), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::statusnames), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Your1stName), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourLastName), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourInitial), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::MailAddress), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::AptNumber), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Town), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::StateName), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Zipcode), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NY_IT201_2020::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::A);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::S);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::status);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Town);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NY_IT201_2020::PrelimFedReturn);
static Slot slots_2020_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_HSA_f8889::thisversion);
static Slot slots_2020_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_MA_1_2020::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_MA_1_2020::thisversion);
static Slot slots_2020_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_VA_760_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_VA_760_2020::yourDOB), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_VA_760_2020::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_VA_760_2020::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_VA_760_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_VA_760_2020::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_VA_760_2020::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_VA_760_2020::DL);
static Slot slots_2020_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_f8606::thisversion);
static Slot slots_2020_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NJ_1040_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NJ_1040_2020::COJ), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NJ_1040_2020::S), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_NJ_1040_2020::F) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NJ_1040_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NJ_1040_2020::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NJ_1040_2020::S);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_NJ_1040_2020::F);
static Slot slots_2020_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_US_1040_Sched_C_2020::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_US_1040_Sched_C_2020::thisversion);
static Slot slots_2020_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_PA_40_2020::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_PA_40_2020::Tax_Rate);
static Slot slots_2020_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::thisversion), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::status), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8d), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2020::taxsolve_CA_540_2020::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::status);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_8d);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2020::taxsolve_CA_540_2020::PrelimFedReturn);
static Slot slots_2021_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NJ_1040_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NJ_1040_2021::COJ), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NJ_1040_2021::S), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NJ_1040_2021::F) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NJ_1040_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NJ_1040_2021::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NJ_1040_2021::S);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NJ_1040_2021::F);
static Slot slots_2021_US_1040_Sched_SE[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L4a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L4c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L5a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L5b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8d) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L5b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_SE_2021::L8d);
static Slot slots_2021_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f8606::thisversion);
static Slot slots_2021_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::status), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8d), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::Your1stName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::YourLastName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::your_socsec), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::street_address), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::apartment), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::town), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::zipcode), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_540_2021::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::status);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_8d);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::town);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_540_2021::PrelimFedReturn);
static Slot slots_2021_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_HSA_f8889::thisversion);
static Slot slots_2021_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_MA_1_2021::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_MA_1_2021::thisversion);
static Slot slots_2021_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NC_D400_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NC_D400_2021::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NC_D400_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NC_D400_2021::flat_tax_rate);
static Slot slots_2021_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::A), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::S), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::status), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::statusnames), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Your1stName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourLastName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourInitial), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::MailAddress), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::AptNumber), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Town), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::StateName), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Zipcode), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::L47a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::L69a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Dep_info), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_NY_IT201_2021::nDeps) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::A);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::S);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::status);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Town);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::L47a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::L69a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::Dep_info);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_NY_IT201_2021::nDeps);
static Slot slots_2021_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_OH_IT1040_2021::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_OH_IT1040_2021::thisversion);
static Slot slots_2021_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_PA_40_2021::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_PA_40_2021::Tax_Rate);
static Slot slots_2021_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::SchedA), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::SchedD), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched1), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched2), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13d), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13e), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13f), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13g), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13h), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13z), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L2a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L3a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L4a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L5a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L6a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L12a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L12b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L25a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L25b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L25c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L27a), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L27b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::L27c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::S4_60b), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::qcgws), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws2c), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws2g), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::status), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::under65), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::over65), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::dependent), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::localtax), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::homemort), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::adj_code_err), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::adjerrcnt), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::brkpt), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::txrt), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::short_trades), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::long_trades), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::total_sales), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::total_costs), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_2021::total_adjs) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13d);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13e);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13f);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13g);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13h);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Sched3_13z);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L12a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L12b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L27a);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L27b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::L27c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::status);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::under65);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::over65);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::adj_code_err);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::adjerrcnt);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::total_costs);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_2021::total_adjs);
static Slot slots_2021_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_US_1040_Sched_C_2021::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_US_1040_Sched_C_2021::thisversion);
static Slot slots_2021_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_VA_760_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_VA_760_2021::yourDOB), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_VA_760_2021::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_VA_760_2021::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_VA_760_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_VA_760_2021::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_VA_760_2021::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_VA_760_2021::DL);
static Slot slots_2021_CA_5805[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_CA_5805_2021::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_CA_5805_2021::thisversion);
static Slot slots_2021_f2210[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::BoxA), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::BoxB), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::BoxC), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::BoxD), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::BoxE), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::Num_Days), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::brkpt), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f2210_2021::txrt) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::BoxE);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::Num_Days);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f2210_2021::txrt);
static Slot slots_2021_f8960[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f8960_2021::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f8960_2021::thisversion);
static Slot slots_2021_f8959[] = { TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f8959_2021::thisversion), TENFORTY_SLOT(OpenTaxSolver2021::taxsolve_f8959_2021::status) };
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f8959_2021::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2021::taxsolve_f8959_2021::status);
static Slot slots_2022_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_HSA_f8889::thisversion);
static Slot slots_2022_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_MA_1_2022::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_MA_1_2022::thisversion);
static Slot slots_2022_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NJ_1040_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NJ_1040_2022::COJ), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NJ_1040_2022::S), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NJ_1040_2022::F) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NJ_1040_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NJ_1040_2022::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NJ_1040_2022::S);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NJ_1040_2022::F);
static Slot slots_2022_f8959[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8959_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8959_2022::status) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8959_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8959_2022::status);
static Slot slots_2022_f8960[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8960_2022::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8960_2022::thisversion);
static Slot slots_2022_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8606::thisversion);
static Slot slots_2022_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::status), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8d), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::Your1stName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::YourLastName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::your_socsec), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::street_address), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::apartment), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::town), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::zipcode), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_540_2022::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::status);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_8d);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::town);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_540_2022::PrelimFedReturn);
static Slot slots_2022_CA_5805[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_sep_single), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_mfj), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_HoH), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::line_11_multiplier), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_CA_5805_2022::line_12_multiplier) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_sep_single);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_mfj);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::thresh_HoH);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::line_11_multiplier);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_CA_5805_2022::line_12_multiplier);
static Slot slots_2022_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NC_D400_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NC_D400_2022::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NC_D400_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NC_D400_2022::flat_tax_rate);
static Slot slots_2022_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::A), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::S), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::status), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::statusnames), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Your1stName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourLastName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourInitial), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::MailAddress), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::AptNumber), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Town), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::StateName), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Zipcode), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::L47a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::L69a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Dep_info), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_NY_IT201_2022::nDeps) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::A);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::S);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::status);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Town);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::L47a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::L69a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::Dep_info);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_NY_IT201_2022::nDeps);
static Slot slots_2022_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_OH_IT1040_2022::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_OH_IT1040_2022::thisversion);
static Slot slots_2022_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_PA_40_2022::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_PA_40_2022::Tax_Rate);
static Slot slots_2022_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::SchedA), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::SchedD), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched1), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched2), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13d), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13e), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13f), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13h), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13z), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1d), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1e), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1f), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1g), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1h), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L1i), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L2a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L3a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L4a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L5a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L6a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L25a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L25b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L25c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L27a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L27b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::L27c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::S4_60b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::qcgws), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws2c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws2g), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::status), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::under65), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::over65), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::dependent), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::localtax), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::homemort), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::adj_code_err), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::adjerrcnt), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::brkpt), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::txrt), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::short_trades), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::long_trades), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::total_sales), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::total_costs), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_2022::total_adjs) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13d);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13e);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13f);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13h);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Sched3_13z);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1d);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1e);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1f);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1g);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1h);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L1i);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L27a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L27b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::L27c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::status);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::under65);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::over65);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::adj_code_err);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::adjerrcnt);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::total_costs);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_2022::total_adjs);
static Slot slots_2022_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_C_2022::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_C_2022::thisversion);
static Slot slots_2022_US_1040_Sched_SE[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L4a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L4c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L5a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L5b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8a), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8b), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8d) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L5b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8a);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8b);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_US_1040_Sched_SE_2022::L8d);
static Slot slots_2022_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_VA_760_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_VA_760_2022::yourDOB), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_VA_760_2022::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_VA_760_2022::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_VA_760_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_VA_760_2022::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_VA_760_2022::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_VA_760_2022::DL);
static Slot slots_2022_f2210[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::BoxA), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::BoxB), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::BoxC), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::BoxD), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::BoxE), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::Num_Days), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::brkpt), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f2210_2022::txrt) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::BoxE);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::Num_Days);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f2210_2022::txrt);
static Slot slots_2022_f8829[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8829_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8829_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8829_2022::f_sch_c_imp_defs_size);
static Slot slots_2022_f8995[] = { TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::thisversion), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f1040i), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f1040_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f1040_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2022::taxsolve_f8995_2022::f_sch_c_imp_defs_size);
static Slot slots_2023_NJ_1040[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NJ_1040_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NJ_1040_2023::COJ), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NJ_1040_2023::S), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NJ_1040_2023::F) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NJ_1040_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NJ_1040_2023::COJ);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NJ_1040_2023::S);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NJ_1040_2023::F);
static Slot slots_2023_US_1040_Sched_C[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_C_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_C_2023::thisversion);
static Slot slots_2023_f8829[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8829_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8829_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8829_2023::f_sch_c_imp_defs_size);
static Slot slots_2023_f8959[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8959_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8959_2023::status) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8959_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8959_2023::status);
static Slot slots_2023_f8960[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8960_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8960_2023::thisversion);
static Slot slots_2023_f8995[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f1040i), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f1040_imp_defs), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f1040_imp_defs_size), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c_imp_defs), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c_imp_defs_size) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f1040i);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f1040_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f1040_imp_defs_size);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c_imp_defs);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8995_2023::f_sch_c_imp_defs_size);
static Slot slots_2023_f8606[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8606::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8606::thisversion);
static Slot slots_2023_CA_540[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::status), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_sub), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5d), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_sub8d), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::Your1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::YourLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::your_socsec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::street_address), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::apartment), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::town), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::zipcode), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_540_2023::PrelimFedReturn) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::status);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_sub);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_5d);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_8c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_add8c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::sched540part2_sub8d);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::town);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_540_2023::PrelimFedReturn);
static Slot slots_2023_HSA_f8889[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_HSA_f8889::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_HSA_f8889::thisversion);
static Slot slots_2023_MA_1[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_MA_1_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_MA_1_2023::thisversion);
static Slot slots_2023_NC_D400[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NC_D400_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NC_D400_2023::flat_tax_rate) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NC_D400_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NC_D400_2023::flat_tax_rate);
static Slot slots_2023_NY_IT201[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::A), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::S), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::status), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::statusnames), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Your1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourInitial), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseInitial), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourSocSec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseSocSec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::MailAddress), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::AptNumber), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Town), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::StateName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Zipcode), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::L47a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::L69a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Dep_info), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_NY_IT201_2023::nDeps) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::A);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::S);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::status);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::statusnames);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourInitial);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseInitial);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::YourSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::SpouseSocSec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::MailAddress);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::AptNumber);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Town);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::StateName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::L47a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::L69a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::Dep_info);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_NY_IT201_2023::nDeps);
static Slot slots_2023_OH_IT1040[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_OH_IT1040_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_OH_IT1040_2023::thisversion);
static Slot slots_2023_PA_40[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_PA_40_2023::Tax_Rate) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_PA_40_2023::Tax_Rate);
static Slot slots_2023_US_1040[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedA), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedB), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedD), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched1), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched2), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13d), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13z), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1d), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1e), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1f), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1g), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1h), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L1i), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L2a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L3a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L4a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L5a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L6a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L25a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L25b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L25c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L27a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L27b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::L27c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::S4_60b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::qcgws), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws2c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws2g), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_SchedD), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_QDCGTW), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_SDTW), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::status), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::under65), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::over65), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::dependent), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::force_print_all_pdf_forms), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::ForceItemize), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::localtax), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::loctaxlimit), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::homemort), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::collectibles_gains), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::ws_sched_D), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::adj_code_err), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::adjerrcnt), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::brkpt), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::txrt), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::LastYearsReturn), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::short_trades), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::long_trades), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::total_sales), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::total_costs), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_2023::total_adjs) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedA);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedB);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched1);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched2);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13d);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Sched3_13z);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1d);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1e);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1f);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1g);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1h);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L1i);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L2a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L3a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L6a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L25a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L25b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L25c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L27a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L27b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::L27c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::S4_60b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::qcgws);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws2c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::amtws2g);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_SchedD);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_QDCGTW);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::Do_SDTW);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::status);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::under65);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::over65);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::dependent);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::force_print_all_pdf_forms);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::ForceItemize);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::localtax);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::loctaxlimit);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::homemort);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::collectibles_gains);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::ws_sched_D);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::adj_code_err);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::adjerrcnt);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::txrt);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::LastYearsReturn);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::short_trades);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::long_trades);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::total_sales);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::total_costs);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_2023::total_adjs);
static Slot slots_2023_US_1040_Sched_SE[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L4a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L4c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L5a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L5b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8a), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8b), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8c), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8d) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L4a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L4c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L5a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L5b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8a);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8b);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8c);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_SE_2023::L8d);
static Slot slots_2023_VA_760[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_VA_760_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_VA_760_2023::yourDOB), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_VA_760_2023::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_VA_760_2023::DL) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_VA_760_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_VA_760_2023::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_VA_760_2023::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_VA_760_2023::DL);
static Slot slots_2023_f2210[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::BoxA), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::BoxB), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::BoxC), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::BoxD), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::BoxE), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::Num_Days), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::brkpt), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f2210_2023::txrt) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::BoxA);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::BoxB);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::BoxC);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::BoxD);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::BoxE);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::Num_Days);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::brkpt);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f2210_2023::txrt);
static Slot slots_2023_AZ_140[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::status), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::Your1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::YourLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::your_socsec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::Spouse1stName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::SpouseLastName), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::spouse_socsec), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::street_address), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::apartment), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::town), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::state), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::zipcode), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::PrelimFedReturn), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_AZ_140_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::status);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::Your1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::YourLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::your_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::Spouse1stName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::SpouseLastName);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::spouse_socsec);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::street_address);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::apartment);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::town);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::state);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::zipcode);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::PrelimFedReturn);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_AZ_140_2023::thisversion);
static Slot slots_2023_US_1040_Sched_E_brokerage_royalties[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_US_1040_Sched_E_brokerage_royalties_2023::thisversion) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_US_1040_Sched_E_brokerage_royalties_2023::thisversion);
static Slot slots_2023_CA_5805[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_sep_single), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_mfj), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_HoH), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::line_11_multiplier), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_CA_5805_2023::line_12_multiplier) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_sep_single);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_mfj);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::thresh_HoH);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::line_11_multiplier);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_CA_5805_2023::line_12_multiplier);
static Slot slots_2023_f8812[] = { TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8812_2023::thisversion), TENFORTY_SLOT(OpenTaxSolver2023::taxsolve_f8812_2023::status) };
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8812_2023::thisversion);
TENFORTY_COPYABLE(OpenTaxSolver2023::taxsolve_f8812_2023::status);
static Slot slots_2018_routines[] = { TENFORTY_SLOT(OpenTaxSolver2018::L), TENFORTY_SLOT(OpenTaxSolver2018::errmsg), TENFORTY_SLOT(OpenTaxSolver2018::infile), TENFORTY_SLOT(OpenTaxSolver2018::outfile), TENFORTY_SLOT(OpenTaxSolver2018::verbose), TENFORTY_SLOT(OpenTaxSolver2018::notappvalue), TENFORTY_SLOT(OpenTaxSolver2018::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2018::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2018::yourDOB), TENFORTY_SLOT(OpenTaxSolver2018::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2018::DL), TENFORTY_SLOT(OpenTaxSolver2018::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2018::writeout_line), TENFORTY_SLOT(OpenTaxSolver2018::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2018::L);
TENFORTY_COPYABLE(OpenTaxSolver2018::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2018::infile);
TENFORTY_COPYABLE(OpenTaxSolver2018::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2018::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2018::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2018::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2018::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2018::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2018::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2018::DL);
TENFORTY_COPYABLE(OpenTaxSolver2018::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2018::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2018::pdf_markup_list);
static Slot slots_2019_routines[] = { TENFORTY_SLOT(OpenTaxSolver2019::L), TENFORTY_SLOT(OpenTaxSolver2019::errmsg), TENFORTY_SLOT(OpenTaxSolver2019::infile), TENFORTY_SLOT(OpenTaxSolver2019::outfile), TENFORTY_SLOT(OpenTaxSolver2019::verbose), TENFORTY_SLOT(OpenTaxSolver2019::notappvalue), TENFORTY_SLOT(OpenTaxSolver2019::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2019::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2019::yourDOB), TENFORTY_SLOT(OpenTaxSolver2019::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2019::DL), TENFORTY_SLOT(OpenTaxSolver2019::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2019::writeout_line), TENFORTY_SLOT(OpenTaxSolver2019::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2019::L);
TENFORTY_COPYABLE(OpenTaxSolver2019::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2019::infile);
TENFORTY_COPYABLE(OpenTaxSolver2019::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2019::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2019::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2019::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2019::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2019::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2019::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2019::DL);
TENFORTY_COPYABLE(OpenTaxSolver2019::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2019::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2019::pdf_markup_list);
static Slot slots_2020_routines[] = { TENFORTY_SLOT(OpenTaxSolver2020::L), TENFORTY_SLOT(OpenTaxSolver2020::errmsg), TENFORTY_SLOT(OpenTaxSolver2020::infile), TENFORTY_SLOT(OpenTaxSolver2020::outfile), TENFORTY_SLOT(OpenTaxSolver2020::verbose), TENFORTY_SLOT(OpenTaxSolver2020::notappvalue), TENFORTY_SLOT(OpenTaxSolver2020::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2020::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2020::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2020::yourDOB), TENFORTY_SLOT(OpenTaxSolver2020::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2020::DL), TENFORTY_SLOT(OpenTaxSolver2020::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2020::writeout_line), TENFORTY_SLOT(OpenTaxSolver2020::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2020::L);
TENFORTY_COPYABLE(OpenTaxSolver2020::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2020::infile);
TENFORTY_COPYABLE(OpenTaxSolver2020::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2020::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2020::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2020::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2020::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2020::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2020::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2020::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2020::DL);
TENFORTY_COPYABLE(OpenTaxSolver2020::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2020::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2020::pdf_markup_list);
static Slot slots_2021_routines[] = { TENFORTY_SLOT(OpenTaxSolver2021::L), TENFORTY_SLOT(OpenTaxSolver2021::errmsg), TENFORTY_SLOT(OpenTaxSolver2021::infile), TENFORTY_SLOT(OpenTaxSolver2021::outfile), TENFORTY_SLOT(OpenTaxSolver2021::verbose), TENFORTY_SLOT(OpenTaxSolver2021::notappvalue), TENFORTY_SLOT(OpenTaxSolver2021::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2021::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2021::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2021::value_was_detected), TENFORTY_SLOT(OpenTaxSolver2021::yourDOB), TENFORTY_SLOT(OpenTaxSolver2021::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2021::DL), TENFORTY_SLOT(OpenTaxSolver2021::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2021::writeout_line), TENFORTY_SLOT(OpenTaxSolver2021::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2021::L);
TENFORTY_COPYABLE(OpenTaxSolver2021::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2021::infile);
TENFORTY_COPYABLE(OpenTaxSolver2021::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2021::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2021::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2021::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2021::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2021::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2021::value_was_detected);
TENFORTY_COPYABLE(OpenTaxSolver2021::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2021::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2021::DL);
TENFORTY_COPYABLE(OpenTaxSolver2021::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2021::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2021::pdf_markup_list);
static Slot slots_2022_routines[] = { TENFORTY_SLOT(OpenTaxSolver2022::L), TENFORTY_SLOT(OpenTaxSolver2022::errmsg), TENFORTY_SLOT(OpenTaxSolver2022::infile), TENFORTY_SLOT(OpenTaxSolver2022::outfile), TENFORTY_SLOT(OpenTaxSolver2022::verbose), TENFORTY_SLOT(OpenTaxSolver2022::notappvalue), TENFORTY_SLOT(OpenTaxSolver2022::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2022::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2022::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2022::value_was_detected), TENFORTY_SLOT(OpenTaxSolver2022::yourDOB), TENFORTY_SLOT(OpenTaxSolver2022::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2022::DL), TENFORTY_SLOT(OpenTaxSolver2022::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2022::writeout_line), TENFORTY_SLOT(OpenTaxSolver2022::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2022::L);
TENFORTY_COPYABLE(OpenTaxSolver2022::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2022::infile);
TENFORTY_COPYABLE(OpenTaxSolver2022::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2022::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2022::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2022::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2022::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2022::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2022::value_was_detected);
TENFORTY_COPYABLE(OpenTaxSolver2022::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2022::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2022::DL);
TENFORTY_COPYABLE(OpenTaxSolver2022::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2022::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2022::pdf_markup_list);
static Slot slots_2023_routines[] = { TENFORTY_SLOT(OpenTaxSolver2023::L), TENFORTY_SLOT(OpenTaxSolver2023::errmsg), TENFORTY_SLOT(OpenTaxSolver2023::infile), TENFORTY_SLOT(OpenTaxSolver2023::outfile), TENFORTY_SLOT(OpenTaxSolver2023::verbose), TENFORTY_SLOT(OpenTaxSolver2023::notappvalue), TENFORTY_SLOT(OpenTaxSolver2023::single_line_entry), TENFORTY_SLOT(OpenTaxSolver2023::whole_line_entry), TENFORTY_SLOT(OpenTaxSolver2023::round_to_whole_dollars), TENFORTY_SLOT(OpenTaxSolver2023::value_was_detected), TENFORTY_SLOT(OpenTaxSolver2023::yourDOB), TENFORTY_SLOT(OpenTaxSolver2023::spouseDOB), TENFORTY_SLOT(OpenTaxSolver2023::DL), TENFORTY_SLOT(OpenTaxSolver2023::do_all_caps), TENFORTY_SLOT(OpenTaxSolver2023::writeout_line), TENFORTY_SLOT(OpenTaxSolver2023::pdf_markup_list) };
TENFORTY_COPYABLE(OpenTaxSolver2023::L);
TENFORTY_COPYABLE(OpenTaxSolver2023::errmsg);
TENFORTY_COPYABLE(OpenTaxSolver2023::infile);
TENFORTY_COPYABLE(OpenTaxSolver2023::outfile);
TENFORTY_COPYABLE(OpenTaxSolver2023::verbose);
TENFORTY_COPYABLE(OpenTaxSolver2023::notappvalue);
TENFORTY_COPYABLE(OpenTaxSolver2023::single_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2023::whole_line_entry);
TENFORTY_COPYABLE(OpenTaxSolver2023::round_to_whole_dollars);
TENFORTY_COPYABLE(OpenTaxSolver2023::value_was_detected);
TENFORTY_COPYABLE(OpenTaxSolver2023::yourDOB);
TENFORTY_COPYABLE(OpenTaxSolver2023::spouseDOB);
TENFORTY_COPYABLE(OpenTaxSolver2023::DL);
TENFORTY_COPYABLE(OpenTaxSolver2023::do_all_caps);
TENFORTY_COPYABLE(OpenTaxSolver2023::writeout_line);
TENFORTY_COPYABLE(OpenTaxSolver2023::pdf_markup_list);
static Program programs[] = {
    { slots_2018_MA_1, sizeof(slots_2018_MA_1) / sizeof(slots_2018_MA_1[0]) },
    { slots_2018_US_1040_Sched_C, sizeof(slots_2018_US_1040_Sched_C) / sizeof(slots_2018_US_1040_Sched_C[0]) },
    { slots_2018_VA_760, sizeof(slots_2018_VA_760) / sizeof(slots_2018_VA_760[0]) },
    { slots_2018_OH_IT1040, sizeof(slots_2018_OH_IT1040) / sizeof(slots_2018_OH_IT1040[0]) },
    { slots_2018_CA_540, sizeof(slots_2018_CA_540) / sizeof(slots_2018_CA_540[0]) },
    { slots_2018_NJ_1040, sizeof(slots_2018_NJ_1040) / sizeof(slots_2018_NJ_1040[0]) },
    { slots_2018_PA_40, sizeof(slots_2018_PA_40) / sizeof(slots_2018_PA_40[0]) },
    { slots_2018_US_1040, sizeof(slots_2018_US_1040) / sizeof(slots_2018_US_1040[0]) },
    { slots_2018_NY_IT201, sizeof(slots_2018_NY_IT201) / sizeof(slots_2018_NY_IT201[0]) },
    { slots_2018_NC_D400, sizeof(slots_2018_NC_D400) / sizeof(slots_2018_NC_D400[0]) },
    { slots_2019_MA_1, sizeof(slots_2019_MA_1) / sizeof(slots_2019_MA_1[0]) },
    { slots_2019_NY_IT201, sizeof(slots_2019_NY_IT201) / sizeof(slots_2019_NY_IT201[0]) },
    { slots_2019_US_1040_Sched_C, sizeof(slots_2019_US_1040_Sched_C) / sizeof(slots_2019_US_1040_Sched_C[0]) },
    { slots_2019_VA_760, sizeof(slots_2019_VA_760) / sizeof(slots_2019_VA_760[0]) },
    { slots_2019_OH_IT1040, sizeof(slots_2019_OH_IT1040) / sizeof(slots_2019_OH_IT1040[0]) },
    { slots_2019_PA_40, sizeof(slots_2019_PA_40) / sizeof(slots_2019_PA_40[0]) },
    { slots_2019_US_1040, sizeof(slots_2019_US_1040) / sizeof(slots_2019_US_1040[0]) },
    { slots_2019_NJ_1040, sizeof(slots_2019_NJ_1040) / sizeof(slots_2019_NJ_1040[0]) },
    { slots_2019_NC_D400, sizeof(slots_2019_NC_D400) / sizeof(slots_2019_NC_D400[0]) },
    { slots_2019_CA_540, sizeof(slots_2019_CA_540) / sizeof(slots_2019_CA_540[0]) },
    { slots_2020_OH_IT1040, sizeof(slots_2020_OH_IT1040) / sizeof(slots_2020_OH_IT1040[0]) },
    { slots_2020_NC_D400, sizeof(slots_2020_NC_D400) / sizeof(slots_2020_NC_D400[0]) },
    { slots_2020_US_1040, sizeof(slots_2020_US_1040) / sizeof(slots_2020_US_1040[0]) },
    { slots_2020_NY_IT201, sizeof(slots_2020_NY_IT201) / sizeof(slots_2020_NY_IT201[0]) },
    { slots_2020_HSA_f8889, sizeof(slots_2020_HSA_f8889) / sizeof(slots_2020_HSA_f8889[0]) },
    { slots_2020_MA_1, sizeof(slots_2020_MA_1) / sizeof(slots_2020_MA_1[0]) },
    { slots_2020_VA_760, sizeof(slots_2020_VA_760) / sizeof(slots_2020_VA_760[0]) },
    { slots_2020_f8606, sizeof(slots_2020_f8606) / sizeof(slots_2020_f8606[0]) },
    { slots_2020_NJ_1040, sizeof(slots_2020_NJ_1040) / sizeof(slots_2020_NJ_1040[0]) },
    { slots_2020_US_1040_Sched_C, sizeof(slots_2020_US_1040_Sched_C) / sizeof(slots_2020_US_1040_Sched_C[0]) },
    { slots_2020_PA_40, sizeof(slots_2020_PA_40) / sizeof(slots_2020_PA_40[0]) },
    { slots_2020_CA_540, sizeof(slots_2020_CA_540) / sizeof(slots_2020_CA_540[0]) },
    { slots_2021_NJ_1040, sizeof(slots_2021_NJ_1040) / sizeof(slots_2021_NJ_1040[0]) },
    { slots_2021_US_1040_Sched_SE, sizeof(slots_2021_US_1040_Sched_SE) / sizeof(slots_2021_US_1040_Sched_SE[0]) },
    { slots_2021_f8606, sizeof(slots_2021_f8606) / sizeof(slots_2021_f8606[0]) },
    { slots_2021_CA_540, sizeof(slots_2021_CA_540) / sizeof(slots_2021_CA_540[0]) },
    { slots_2021_HSA_f8889, sizeof(slots_2021_HSA_f8889) / sizeof(slots_2021_HSA_f8889[0]) },
    { slots_2021_MA_1, sizeof(slots_2021_MA_1) / sizeof(slots_2021_MA_1[0]) },
    { slots_2021_NC_D400, sizeof(slots_2021_NC_D400) / sizeof(slots_2021_NC_D400[0]) },
    { slots_2021_NY_IT201, sizeof(slots_2021_NY_IT201) / sizeof(slots_2021_NY_IT201[0]) },
    { slots_2021_OH_IT1040, sizeof(slots_2021_OH_IT1040) / sizeof(slots_2021_OH_IT1040[0]) },
    { slots_2021_PA_40, sizeof(slots_2021_PA_40) / sizeof(slots_2021_PA_40[0]) },
    { slots_2021_US_1040, sizeof(slots_2021_US_1040) / sizeof(slots_2021_US_1040[0]) },
    { slots_2021_US_1040_Sched_C, sizeof(slots_2021_US_1040_Sched_C) / sizeof(slots_2021_US_1040_Sched_C[0]) },
    { slots_2021_VA_760, sizeof(slots_2021_VA_760) / sizeof(slots_2021_VA_760[0]) },
    { slots_2021_CA_5805, sizeof(slots_2021_CA_5805) / sizeof(slots_2021_CA_5805[0]) },
    { slots_2021_f2210, sizeof(slots_2021_f2210) / sizeof(slots_2021_f2210[0]) },
    { slots_2021_f8960, sizeof(slots_2021_f8960) / sizeof(slots_2021_f8960[0]) },
    { slots_2021_f8959, sizeof(slots_2021_f8959) / sizeof(slots_2021_f8959[0]) },
    { slots_2022_HSA_f8889, sizeof(slots_2022_HSA_f8889) / sizeof(slots_2022_HSA_f8889[0]) },
    { slots_2022_MA_1, sizeof(slots_2022_MA_1) / sizeof(slots_2022_MA_1[0]) },
    { slots_2022_NJ_1040, sizeof(slots_2022_NJ_1040) / sizeof(slots_2022_NJ_1040[0]) },
    { slots_2022_f8959, sizeof(slots_2022_f8959) / sizeof(slots_2022_f8959[0]) },
    { slots_2022_f8960, sizeof(slots_2022_f8960) / sizeof(slots_2022_f8960[0]) },
    { slots_2022_f8606, sizeof(slots_2022_f8606) / sizeof(slots_2022_f8606[0]) },
    { slots_2022_CA_540, sizeof(slots_2022_CA_540) / sizeof(slots_2022_CA_540[0]) },
    { slots_2022_CA_5805, sizeof(slots_2022_CA_5805) / sizeof(slots_2022_CA_5805[0]) },
    { slots_2022_NC_D400, sizeof(slots_2022_NC_D400) / sizeof(slots_2022_NC_D400[0]) },
    { slots_2022_NY_IT201, sizeof(slots_2022_NY_IT201) / sizeof(slots_2022_NY_IT201[0]) },
    { slots_2022_OH_IT1040, sizeof(slots_2022_OH_IT1040) / sizeof(slots_2022_OH_IT1040[0]) },
    { slots_2022_PA_40, sizeof(slots_2022_PA_40) / sizeof(slots_2022_PA_40[0]) },
    { slots_2022_US_1040, sizeof(slots_2022_US_1040) / sizeof(slots_2022_US_1040[0]) },
    { slots_2022_US_1040_Sched_C, sizeof(slots_2022_US_1040_Sched_C) / sizeof(slots_2022_US_1040_Sched_C[0]) },
    { slots_2022_US_1040_Sched_SE, sizeof(slots_2022_US_1040_Sched_SE) / sizeof(slots_2022_US_1040_Sched_SE[0]) },
    { slots_2022_VA_760, sizeof(slots_2022_VA_760) / sizeof(slots_2022_VA_760[0]) },
    { slots_2022_f2210, sizeof(slots_2022_f2210) / sizeof(slots_2022_f2210[0]) },
    { slots_2022_f8829, sizeof(slots_2022_f8829) / sizeof(slots_2022_f8829[0]) },
    { slots_2022_f8995, sizeof(slots_2022_f8995) / sizeof(slots_2022_f8995[0]) },
    { slots_2023_NJ_1040, sizeof(slots_2023_NJ_1040) / sizeof(slots_2023_NJ_1040[0]) },
    { slots_2023_US_1040_Sched_C, sizeof(slots_2023_US_1040_Sched_C) / sizeof(slots_2023_US_1040_Sched_C[0]) },
    { slots_2023_f8829, sizeof(slots_2023_f8829) / sizeof(slots_2023_f8829[0]) },
    { slots_2023_f8959, sizeof(slots_2023_f8959) / sizeof(slots_2023_f8959[0]) },
    { slots_2023_f8960, sizeof(slots_2023_f8960) / sizeof(slots_2023_f8960[0]) },
    { slots_2023_f8995, sizeof(slots_2023_f8995) / sizeof(slots_2023_f8995[0]) },
    { slots_2023_f8606, sizeof(slots_2023_f8606) / sizeof(slots_2023_f8606[0]) },
    { slots_2023_CA_540, sizeof(slots_2023_CA_540) / sizeof(slots_2023_CA_540[0]) },
    { slots_2023_HSA_f8889, sizeof(slots_2023_HSA_f8889) / sizeof(slots_2023_HSA_f8889[0]) },
    { slots_2023_MA_1, sizeof(slots_2023_MA_1) / sizeof(slots_2023_MA_1[0]) },
    { slots_2023_NC_D400, sizeof(slots_2023_NC_D400) / sizeof(slots_2023_NC_D400[0]) },
    { slots_2023_NY_IT201, sizeof(slots_2023_NY_IT201) / sizeof(slots_2023_NY_IT201[0]) },
    { slots_2023_OH_IT1040, sizeof(slots_2023_OH_IT1040) / sizeof(slots_2023_OH_IT1040[0]) },
    { slots_2023_PA_40, sizeof(slots_2023_PA_40) / sizeof(slots_2023_PA_40[0]) },
    { slots_2023_US_1040, sizeof(slots_2023_US_1040) / sizeof(slots_2023_US_1040[0]) },
    { slots_2023_US_1040_Sched_SE, sizeof(slots_2023_US_1040_Sched_SE) / sizeof(slots_2023_US_1040_Sched_SE[0]) },
    { slots_2023_VA_760, sizeof(slots_2023_VA_760) / sizeof(slots_2023_VA_760[0]) },
    { slots_2023_f2210, sizeof(slots_2023_f2210) / sizeof(slots_2023_f2210[0]) },
    { slots_2023_AZ_140, sizeof(slots_2023_AZ_140) / sizeof(slots_2023_AZ_140[0]) },
    { slots_2023_US_1040_Sched_E_brokerage_royalties, sizeof(slots_2023_US_1040_Sched_E_brokerage_royalties) / sizeof(slots_2023_US_1040_Sched_E_brokerage_royalties[0]) },
    { slots_2023_CA_5805, sizeof(slots_2023_CA_5805) / sizeof(slots_2023_CA_5805[0]) },
    { slots_2023_f8812, sizeof(slots_2023_f8812) / sizeof(slots_2023_f8812[0]) },
    { slots_2018_routines, sizeof(slots_2018_routines) / sizeof(slots_2018_routines[0]) },
    { slots_2019_routines, sizeof(slots_2019_routines) / sizeof(slots_2019_routines[0]) },
    { slots_2020_routines, sizeof(slots_2020_routines) / sizeof(slots_2020_routines[0]) },
    { slots_2021_routines, sizeof(slots_2021_routines) / sizeof(slots_2021_routines[0]) },
    { slots_2022_routines, sizeof(slots_2022_routines) / sizeof(slots_2022_routines[0]) },
    { slots_2023_routines, sizeof(slots_2023_routines) / sizeof(slots_2023_routines[0]) },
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
    2018: 90,
    2019: 91,
    2020: 92,
    2021: 93,
    2022: 94,
    2023: 95,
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
    global do_all_caps_2018, do_all_caps_2019, do_all_caps_2020, do_all_caps_2021, do_all_caps_2022, do_all_caps_2023
    do_all_caps_2018 = 0
    do_all_caps_2019 = 0
    do_all_caps_2020 = 0
    do_all_caps_2021 = 0
    do_all_caps_2022 = 0
    do_all_caps_2023 = 0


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
