// Test-only probe, built with the same compiler flags as the package.
// Count real workers in this R process without calling R on any worker.
#define R_NO_REMAP
#include <Rinternals.h>
#include <omp.h>
#ifndef _OPENMP
#error "MM-10 requires OpenMP for the diagnostic build"
#endif

extern "C" SEXP team_size() {
    int workers = 0;
    #pragma omp parallel reduction(+:workers)
    { workers += 1; }
    return Rf_ScalarInteger(workers);
}
