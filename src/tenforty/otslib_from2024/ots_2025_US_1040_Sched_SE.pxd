# distutils: language = c++

cdef extern from "ots_amalgamation_from2024.cpp" namespace "OpenTaxSolver2025::taxsolve_US_1040_Sched_SE_2025":
    int main( int argc, char *argv[] )
