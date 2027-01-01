#define CATCH_CONFIG_MAIN
#include "catch.hpp"
#include "label_error.h"

TEST_CASE("scalar label error counts wrong decisions at either end") {
    const double truth[] = {0, 1, 0, 1};
    const double other[] = {1, 0, 1, 0};
    const double partial[] = {1, 1, 0, 0};
    CHECK(modelmetrics::label_error(truth, truth, 4) == 0.0);
    CHECK(modelmetrics::label_error(truth, other, 4) == 1.0);
    CHECK(modelmetrics::label_error(truth, partial, 4) == 0.5);
}

TEST_CASE("two wrong labels out of eight") {
    const double truth[] = {0, 0, 0, 1, 0, 1, 1, 1};
    const double decisions[] = {0, 0, 0, 0, 1, 1, 1, 1};
    CHECK(modelmetrics::label_error(truth, decisions, 8) == 0.25);
}
