#define CATCH_CONFIG_MAIN
#include "catch.hpp"
#include "label_error.h"
#include "core/counts.hpp"

static double label_error(const double* truth, const double* decisions, std::size_t n) {
    double wrong = 0;
    for (std::size_t i = 0; i < n; ++i)
        wrong += modelmetrics::mismatch_mass(truth[i], decisions[i], 1.0);
    return wrong / n;
}

TEST_CASE("scalar label error counts wrong decisions at either end") {
    const double truth[] = {0, 1, 0, 1};
    const double other[] = {1, 0, 1, 0};
    const double partial[] = {1, 1, 0, 0};
    CHECK(label_error(truth, truth, 4) == 0.0);
    CHECK(label_error(truth, other, 4) == 1.0);
    CHECK(label_error(truth, partial, 4) == 0.5);
}

TEST_CASE("two wrong labels out of eight") {
    const double truth[] = {0, 0, 0, 1, 0, 1, 1, 1};
    const double decisions[] = {0, 0, 0, 0, 1, 1, 1, 1};
    CHECK(label_error(truth, decisions, 8) == 0.25);
}

TEST_CASE("one cell per row and exact comparison at a tie") {
    using namespace modelmetrics;
    CHECK(cell(false, false) == TN);
    CHECK(cell(false, true) == FP);
    CHECK(cell(true, false) == FN);
    CHECK(cell(true, true) == TP);
    for (bool lower : {false, true}) {
        CHECK_FALSE(passes(.5, .5, false, lower));
        CHECK(passes(.5, .5, true, lower));
        CHECK(passes(.6, .5, false, lower) == !lower);
        CHECK(passes(.4, .5, true, lower) == lower);
    }
    CHECK(mismatch_mass(2, 1, 1.5) == 1.5);
}
