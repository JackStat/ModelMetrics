#define CATCH_CONFIG_MAIN
#include "catch.hpp"
#include "label_error.h"
#include "core/calibration.hpp"
#include "core/counts.hpp"
#include "core/curves.hpp"
#include "core/gains.hpp"
#include "core/loss.hpp"
#include "core/residuals.hpp"
#include "core/auc.hpp"
#include "core/weighted_auc.hpp"
#include <limits>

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

TEST_CASE("binomial loss clips only at the declared bounds") {
    using modelmetrics::binomial_loss;
    const double eps = 1e-15;
    CHECK(binomial_loss(false, 0) == -std::log1p(-eps));
    CHECK(binomial_loss(true, 0) == -std::log(eps));
    CHECK(binomial_loss(false, 1) == -std::log1p(-(1 - eps)));
    CHECK(binomial_loss(true, 1) == -std::log(1 - eps));
    CHECK(binomial_loss(false, 1e-12) == -std::log1p(-1e-12));
    CHECK(binomial_loss(true, .25) == -std::log(.25));
}

TEST_CASE("weighted mean loss preserves finite contributions at extreme scales") {
    modelmetrics::MeanLoss large(1e308);
    large.add(10, 5e307);
    large.add(12, 5e307);
    CHECK(large.value() == 11);
    modelmetrics::MeanLoss small(1e200);
    small.add(1e300, 1e-200);
    CHECK(small.value() / 1e-100 == Approx(1.0));
}

TEST_CASE("mean loss retains subnormal means and rescales mixed magnitudes") {
    const double tiny = std::numeric_limits<double>::denorm_min();
    modelmetrics::MeanLoss mean(2);
    mean.add(tiny, 1);
    mean.add(tiny, 1);
    CHECK(mean.value() == tiny);
    modelmetrics::MeanLoss mixed(3);
    mixed.add(0, 1);
    mixed.add(1, 1);
    mixed.add(8, 1);
    CHECK(mixed.value() == 3);
}

TEST_CASE("weighted residuals retain the exponent until the final root") {
    modelmetrics::ResidualSum squared, tiny, weighted;
    squared.add(1e200, 1, true);
    tiny.add(1e-200, 1, true);
    weighted.add(1e200, 1e-200, true);
    weighted.add(0, 1, true);
    CHECK(std::isinf(squared.mean(1)));
    CHECK(squared.mean(1, true) / 1e200 == Approx(1));
    CHECK(tiny.mean(1, true) / 1e-200 == Approx(1));
    CHECK(weighted.mean(1) / 1e200 == Approx(1));
}

TEST_CASE("serial rank blocks award half credit only at exact ties") {
    const double y[] = {0, 1, 0, 0, 1};
    const double x[] = {.05, .15, .15, .3, .5};
    const double same[] = {.5, .5, .5, .5, .5};
    const double adjacent[] = {.5, std::nextafter(.5, 1.)};
    CHECK(modelmetrics::binary_auc(y, x, 5) == .75);
    CHECK(modelmetrics::binary_auc(y, same, 5) == .5);
    CHECK(modelmetrics::binary_auc(y, adjacent, 2) == 1);
}

TEST_CASE("ranking pair counts exceed 32 bits without overflow") {
    const int n = 200000;
    std::vector<double> y(n), x(n, .5);
    std::fill(y.begin(), y.begin() + n / 2, 1.);
    CHECK(modelmetrics::binary_auc(y.data(), x.data(), n) == .5);
    CHECK(modelmetrics::binary_auc(y.data(), y.data(), n) == 1.);
}

TEST_CASE("AUC dispatch verifies all keys and restarts from the original rows") {
    using modelmetrics::AucRoute;
    const int n = 20000;
    std::vector<int> y(n);
    std::vector<double> x(n);
    for (int i = 0; i < n; ++i) y[i] = i % 3 == 0;
    auto check = [&](AucRoute route) {
        const auto result = modelmetrics::fast_auc(y.data(), x.data(), n);
        CHECK(result.route == route);
        CHECK(result.value == modelmetrics::binary_auc(y.data(), x.data(), n));
    };
    std::iota(x.begin(), x.end(), 0.);
    check(AucRoute::ordered);
    std::reverse(x.begin(), x.end());
    check(AucRoute::ordered);
    std::fill(x.begin(), x.end(), .5);
    check(AucRoute::ordered);
    for (int i = 0; i < n; ++i) x[i] = i % 1001;
    check(AucRoute::bounded);
    x.back() = 1000.5;
    check(AucRoute::fallback);
    for (int i = 0; i < n; ++i) x[i] = (i % 10001) / 10000.;
    check(AucRoute::grid);
    x.back() = std::nextafter(.5, 1.);
    check(AucRoute::fallback);
    x.back() = -1;
    check(AucRoute::fallback);
    for (int i = 0; i < n; ++i) x[i] = (i % 57 - 28) * 1e10;
    check(AucRoute::sparse);
    for (int i = 128; i < n; ++i) x[i] = i;
    check(AucRoute::fallback);
    for (int i = 0; i < n; ++i) x[i] = (i * 7919 % n) / 7.;
    check(AucRoute::partition);
    x.back() = 1e100;
    check(AucRoute::fallback);
    x.front() = -1e308;
    x.back() = 1e308;
    check(AucRoute::fallback);
    for (int i = 0; i < n; ++i)
        x[i] = -(i * 7919 % n) * std::numeric_limits<double>::denorm_min();
    check(AucRoute::fallback);
}

TEST_CASE("AUC pair credit widens before multiplying at the length limit") {
    modelmetrics::AucCounts events, others;
    const int n = std::numeric_limits<int>::max();
    others.others = n / 2;
    events.events = n - others.others;
    modelmetrics::PairCredit credit;
    credit.add(others);
    credit.add(events);
    CHECK(credit.value(n) == 1.);
}

TEST_CASE("weighted AUC groups exact ties before counting either class") {
    const double y[] = {0, 1, 0, 1};
    const double w[] = {2, 3, 1, 4};
    const double tied[] = {.5, .5, .5, .5};
    const double scores[] = {.1, .5, .9, .5};
    const double ascending[] = {.1, .5, .5, .9};
    const double descending[] = {.9, .5, .5, .1};
    CHECK(modelmetrics::weighted_auc(y, tied, w, 4, 4, 2) == .5);
    CHECK(modelmetrics::weighted_auc(y, scores, w, 4, 4, 2) == Approx(2. / 3));
    CHECK(modelmetrics::weighted_auc(y, ascending, w, 4, 4, 2) == Approx(19.5 / 21));
    CHECK(modelmetrics::weighted_auc(y, descending, w, 4, 4, 2) == Approx(1.5 / 21));
}

TEST_CASE("class scaling protects products at both ends of the exponent range") {
    const double y[] = {0, 1, 0};
    const double scores[] = {-1, 0, 1};
    for (double unit : {1e-300, 1e300, std::numeric_limits<double>::denorm_min()}) {
        const double w[] = {2 * unit, 3 * unit, unit};
        CHECK(modelmetrics::weighted_auc(y, scores, w, 3, w[1], w[0]) == Approx(2. / 3));
    }
}

TEST_CASE("ROC clips a slope at both edges and ignores vertical width") {
    using modelmetrics::clipped_area;
    CHECK(clipped_area(0, 0, 1, 1, .2, .6) == Approx(.16));
    CHECK(clipped_area(.5, .5, .5, 1, .25, .75) == 0.);
    CHECK(clipped_area(0, .5, .5, .5, .25, .75) == .125);
}

TEST_CASE("one block sweep yields distinct PR summaries and the first signed KS") {
    const double negative[] = {0, 1, 0}, positive[] = {1, 0, 1};
    int rows = 0;
    const auto result = modelmetrics::ranking_curves(negative, positive, 3, .25, .75,
        [&](int i, double, double, double x, double y, double pr) {
            CHECK(i == rows++);
            if (i == 0) CHECK(pr == 1.);
            if (i == 3) {
                CHECK(x == 1.);
                CHECK(y == 1.);
                CHECK(pr == Approx(2. / 3));
            }
        });
    CHECK(result.auc == .5);
    CHECK(result.pauc == .25);
    CHECK(result.average_precision == Approx(5. / 6));
    CHECK(result.pr_auc_trapezoid == Approx(19. / 24));
    CHECK(result.ks_index == 1);
    CHECK(result.ks_signed == .5);
}

TEST_CASE("gains include whole blocks and accumulate the last band directly") {
    using namespace modelmetrics::gains;
    const double negative[] = {2, 0, 1e-200}, positive[] = {0, 3, 0};
    Measures points[3], bands[10];
    int index[10];
    auto point = [&](int i, const Measures& row) { points[i] = row; };
    auto decile = [&](int j, int i, const Measures& row) {
        index[j] = i;
        bands[j] = row;
    };
    sweep(negative, positive, 3, point, decile);
    CHECK(points[0].depth == Approx(.4));
    CHECK(points[0].lift == 0);
    CHECK(index[3] == 0);
    CHECK(bands[3].weight == 0);
    CHECK(std::isnan(bands[3].event_rate));
    CHECK(std::isnan(bands[3].lift));
    CHECK(index[4] == 1);
    CHECK(bands[4].lift == Approx(5. / 3));
    CHECK(index[9] == 2);
    CHECK(bands[9].weight == 1e-200);
    CHECK(points[2].capture == 1);
    CHECK(points[2].lift == 1);
    CHECK(lift(1e-300, 1e300, 2e-300, 1e300) == Approx(.5));
    CHECK_THROWS_AS(sweep(negative, positive, 1, point, decile), std::invalid_argument);
    CHECK_THROWS_AS(sweep(positive, positive, 1, point, decile), std::invalid_argument);
}

TEST_CASE("calibration bins own their lower edge and the last one owns 1") {
    const double edges[] = {0, .5, 1}, below = std::nextafter(.5, 0.);
    modelmetrics::Calibration table(edges, 2);
    CHECK(std::isnan(table.oe()));
    table.add(false, 0, 1);
    CHECK(std::isnan(table.oe()));
    CHECK(table.ece() == 0);
    table.add(true, below, 1);
    table.add(false, .5, 1);
    table.add(true, 1, 1);
    CHECK(table[0].rows == 2);
    CHECK(table[1].rows == 2);
    CHECK(table[0].events == 1);
    CHECK(table[1].mean_predicted() == .75);
    CHECK(table.ece() == Approx(.25));
    CHECK(table.oe() == Approx(1));
}

TEST_CASE("calibration keeps ratios exact where masses leave the double range") {
    const double edges[] = {0, .25, .5, 1};
    modelmetrics::Calibration table(edges, 3);
    table.add(true, 1e-200, 1e-200);
    table.add(false, 0, 1e300);
    CHECK(table.total().expected.value() == 0);
    CHECK(table.oe() / 1e200 == Approx(1));
    CHECK(table[1].rows == 0);
    CHECK(table[1].weight.value() == 0);
    modelmetrics::Calibration tenths(edges, 3);
    for (int i = 0; i < 7; ++i) tenths.add(true, 1, .1);
    CHECK(tenths[2].event_rate() == 1);
    CHECK(tenths[2].weight.over(tenths.total().weight) == 1);
    CHECK(tenths.ece() == 0);
}
