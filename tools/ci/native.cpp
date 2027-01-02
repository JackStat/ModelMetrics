#define CATCH_CONFIG_MAIN
#include "catch.hpp"
#include "label_error.h"
#include "core/blocks.hpp"
#include "core/calibration.hpp"
#include "core/counts.hpp"
#include "core/curves.hpp"
#include "core/gains.hpp"
#include "core/loss.hpp"
#include "core/ordering.hpp"
#include "core/residuals.hpp"
#include "core/areas.hpp"
#include "core/auc.hpp"
#include "core/scan.hpp"
#include "core/weighted_auc.hpp"
#include "core/workers.hpp"
#include <atomic>
#include <chrono>
#include <limits>
#include <numeric>
#include <random>

// Independent of every route in the package: one global sort of row numbers.
template<class Y>
static double reference_auc(const Y* y, const double* x, int n) {
    std::vector<int> index(n);
    std::iota(index.begin(), index.end(), 0);
    std::sort(index.begin(), index.end(), [x](int a, int b) { return x[a] < x[b]; });
    return modelmetrics::scan_auc(y, x, n, [&](int i) { return index[i]; });
}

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
    CHECK(modelmetrics::sorted_auc(y, x, 5) == .75);
    CHECK(modelmetrics::sorted_auc(y, same, 5) == .5);
    CHECK(modelmetrics::sorted_auc(y, adjacent, 2) == 1);
}

TEST_CASE("ranking pair counts exceed 32 bits without overflow") {
    const int n = 200000;
    std::vector<double> y(n), x(n, .5);
    std::fill(y.begin(), y.begin() + n / 2, 1.);
    CHECK(reference_auc(y.data(), x.data(), n) == .5);
    CHECK(modelmetrics::sorted_auc(y.data(), y.data(), n) == 1.);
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
        CHECK(result.value == reference_auc(y.data(), x.data(), n));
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

TEST_CASE("side by side sums keep what a plain sum loses") {
    using namespace modelmetrics;
    std::vector<double> x(3 * block_rows + 5, 1);
    x[3] = 1e16;
    x[block_rows + 3] = 1e-3;
    LaneSum sum;
    double plain = 0;
    for (double value : x) plain += value;
    for (std::size_t i = 0; i < x.size(); i += block_rows)
        sum.add(static_cast<int>(std::min<std::size_t>(block_rows, x.size() - i)), [&](int j) { return x[i + j]; });
    const double rest = static_cast<double>(x.size() - 2) + 1e-3;
    CHECK(sum.value() == 1e16 + rest);
    CHECK(plain != sum.value());
    LaneSum few;
    const double three[] = {.1, .2, .3};
    few.add(3, [&](int i) { return three[i]; });
    CHECK(few.value() == Approx(.6).epsilon(1e-15));
    CHECK(LaneSum().value() == 0);
    // The one that 1e16 rounds away survives in its lane until the end.
    LaneSum cancel;
    cancel.add(lanes + 1, [](int i) { return i == 0 ? 1e16 : i == 1 ? -1e16 : i == lanes; });
    CHECK(cancel.value() == 1);
    // 2^53 + 1 is not a double. The one left over from the first block has to
    // meet the one in the second.
    LaneSum carried;
    for (int start : {0, block_rows})
        carried.add(block_rows, [=](int i) { return start + i == 0 ? 0x1p53 : (start + i) % block_rows == block_rows - lanes; });
    CHECK(carried.value() == 0x1p53 + 2);
}

TEST_CASE("ordinary terms and the scaled fallback give the same sums") {
    using namespace modelmetrics;
    std::mt19937_64 random(23);
    std::uniform_real_distribution<double> u;
    for (int n : {1, lanes - 1, lanes, lanes + 1, block_rows}) for (bool square : {false, true}) {
        std::vector<double> term(n), w(n);
        ScaledSum reference;
        ResidualSum single;
        for (int i = 0; i < n; ++i) {
            term[i] = i % 5 ? std::ldexp(u(random), i % 60 - 30) : 0;
            w[i] = u(random) + .01;
            reference.add(term[i], w[i], square);
            single.add(term[i], w[i], square);
        }
        BlockSum block, unit;
        block.add(term.data(), w.data(), n, square);
        unit.add(term.data(), nullptr, n, square);
        // The same steps in the same order give the same bits.
        CHECK(single.value() == reference.value());
        CHECK(single.mean(3) == reference.mean(3));
        CHECK(single.mean(3, true) == reference.mean(3, true));
        CHECK(block.mean(3) == Approx(reference.mean(3)).epsilon(1e-14));
        ScaledSum one;
        for (double value : term) one.add(value, 1, square);
        CHECK(unit.mean(7, true) == Approx(one.mean(7, true)).epsilon(1e-14));
    }
}

TEST_CASE("one extreme term sends its block to the scaled sum") {
    using namespace modelmetrics;
    const double infinity = std::numeric_limits<double>::infinity();
    CHECK(ordinary(least));
    CHECK(ordinary(most));
    for (double odd : {std::nextafter(least, 0.), std::nextafter(most, infinity), infinity, -1.,
                       std::numeric_limits<double>::quiet_NaN(), 0.}) CHECK_FALSE(ordinary(odd));
    for (double odd : {1e200, 1e-200, 1e-310}) {
        std::vector<double> term(block_rows, 0.), w(block_rows, 1.);
        CHECK(all_ordinary(term.data(), block_rows));
        term[100] = odd;
        CHECK_FALSE(all_ordinary(term.data(), block_rows));
        BlockSum sum;
        sum.add(term.data(), nullptr, block_rows, true);
        CHECK(sum.mean(1, true) / odd == Approx(1));
        // The weight is odd instead, next to a block added directly.
        std::fill(term.begin(), term.end(), 1.);
        std::fill(w.begin(), w.end(), 0x1p-1000);
        BlockSum mixed;
        mixed.add(term.data(), w.data(), block_rows, true);
        CHECK(mixed.mean(0x1p-1000) == block_rows);
        mixed.add(term.data(), nullptr, block_rows, false);
        CHECK(mixed.mean(block_rows) == 1);
    }
}

TEST_CASE("residuals wider than any double keep their mean and root") {
    using namespace modelmetrics;
    const double big = std::numeric_limits<double>::max();
    const double y[] = {big, 1}, x[] = {-big, 1}, w[] = {.25, .25};
    Residuals sums(true, true, false), weighted(true, true, false);
    sums.add(y, x, nullptr, 2);
    CHECK(sums.absolute.mean(2) == big);
    CHECK(sums.square.mean(4, true) == big);
    weighted.add(y, x, w, 2);
    CHECK(weighted.absolute.mean(.5) == big);
}

TEST_CASE("the block check finds one bad value at any position") {
    using namespace modelmetrics;
    const double inf = std::numeric_limits<double>::infinity();
    const double nan = std::numeric_limits<double>::quiet_NaN();
    const int n = 21;
    std::vector<double> y(n, 1), x(n, .5), w(n, 2);
    std::vector<int> id(n, 3);
    RowRule score{}, probability{}, count{}, positive{}, real{};
    score.binary = probability.binary = probability.probability = count.count = positive.positive = true;
    for (const RowRule& rule : {score, probability, count, positive, real}) {
        auto clean = [&]() { return clean_block(y.data(), x.data(), w.data(), id.data(), 3, n, rule); };
        CHECK(clean());
        CHECK(clean_block(y.data(), x.data(), nullptr, nullptr, 0, n, rule));
        for (int i = 0; i < n; ++i) {
            auto with = [&](std::vector<double>& column, double value) {
                const double old = column[i];
                column[i] = value;
                const bool result = clean();
                column[i] = old;
                return result;
            };
            for (double bad : {nan, inf, -inf}) for (auto* column : {&y, &x, &w})
                CHECK_FALSE(with(*column, bad));
            CHECK_FALSE(with(w, -1e-300));
            CHECK(with(w, 0));
            CHECK(with(y, 2) == !rule.binary);
            CHECK(with(y, .5) == (rule.positive || (!rule.binary && !rule.count)));
            CHECK(with(y, -1) == (!rule.binary && !rule.count && !rule.positive));
            CHECK(with(x, -1e-300) == !(rule.probability || rule.count || rule.positive));
            CHECK(with(x, std::nextafter(1., 2.)) == !rule.probability);
            CHECK(with(x, 1));
            for (int bad : {0, 4, std::numeric_limits<int>::min()}) {
                id[i] = bad;
                CHECK_FALSE(clean());
                id[i] = 3;
            }
        }
    }
}

TEST_CASE("a block tally has the bits of the row tally") {
    using namespace modelmetrics;
    std::mt19937_64 random(7);
    std::uniform_real_distribution<double> u;
    for (int trial = 0; trial < 64; ++trial) {
        const int n = trial % 3 ? block_rows : 13;
        RowRule rule{};
        rule.labels = trial % 4 == 0;
        rule.binary = !rule.labels;
        rule.decide = trial % 2 == 1;
        rule.cutoff = .5;
        rule.inclusive = trial & 4;
        rule.lower = trial & 8;
        std::vector<double> y(n), x(n), w(n);
        for (int i = 0; i < n; ++i) {
            y[i] = u(random) < .4;
            x[i] = rule.labels ? std::floor(3 * u(random)) : std::floor(9 * u(random)) / 8;
            w[i] = i % 7 ? u(random) * 1e3 : 0;
        }
        const double* mass = trial & 16 ? w.data() : nullptr;
        std::vector<int> yes(n);
        if (rule.decide) decisions(x.data(), n, rule, yes.data());
        Tally block, row;
        block.add(y.data(), x.data(), mass, n, yes.data(), rule);
        for (int i = 0; i < n; ++i) {
            const bool passed = rule.decide && passes(x[i], .5, rule.inclusive, rule.lower);
            CHECK(yes[i] == passed);
            row.add(y[i], x[i], mass ? w[i] : 1, passed, rule);
        }
        CHECK(block.rows == row.rows);
        CHECK(block.total == row.total);
        CHECK(block.positive == row.positive);
        CHECK(block.negative == row.negative);
        CHECK(block.wrong == row.wrong);
        for (int j = 0; j < 4; ++j) CHECK(block.cells[j] == row.cells[j]);
    }
}

TEST_CASE("a cutoff search agrees with comparing every cutoff") {
    using namespace modelmetrics;
    for (int k = 1; k <= 9; ++k) for (bool inclusive : {false, true}) for (bool lower : {false, true}) {
        std::vector<double> cutoff(k);
        for (int j = 0; j < k; ++j) cutoff[j] = (lower ? j : k - j) / 2;
        const Ladder first(cutoff, inclusive, lower);
        for (double score = -1; score <= 6; score += .25) {
            int expected = 0;
            while (expected < k && !passes(score, cutoff[expected], inclusive, lower)) ++expected;
            CHECK(first(score) == expected);
        }
    }
}

TEST_CASE("pair counting and sorting agree around the switch") {
    using namespace modelmetrics;
    std::mt19937_64 random(11);
    for (int a : {0, 1, 2, 40, 64, 70, 500}) for (int b : {0, 1, 3, 33, 64, 90, 5000}) {
        std::vector<double> events(a), others(b);
        for (double& value : events) value = static_cast<double>(random() % 50) / 7;
        for (double& value : others) value = static_cast<double>(random() % 40) / 7;
        std::int64_t expected = 0;
        for (double e : events) for (double o : others) expected += (o < e) + (o <= e);
        CHECK(twice_wins(events.data(), a, others.data(), b) == expected);
    }
}

TEST_CASE("cases come back in order from every route") {
    using namespace modelmetrics;
    std::mt19937_64 random(5);
    std::uniform_real_distribution<double> u;
    const double tiny = std::numeric_limits<double>::denorm_min();
    for (int shape = 0; shape < 9; ++shape) for (int n : {1, 2, 127, 128, 3000}) {
        std::vector<Case> rows(n);
        for (int i = 0; i < n; ++i) {
            const double z = u(random);
            const double scores[] = {z, double(i), double(-i), 5, std::floor(z * 20), std::exp(1400 * z - 700),
                                     i ? z : 1e308, (2 * z - 1) * 1.7e308, std::floor(z * 1000) * tiny};
            rows[i] = {scores[shape], i % 11 ? (z < .3 ? 1 + z : -1 - z) : 0};
        }
        const std::vector<Case> cases = order_cases(n, [&](int i) { return rows[i]; });
        std::vector<std::pair<double, double>> expected, got;
        for (const Case& row : rows) if (row.mass != 0) expected.push_back({row.score, row.mass});
        for (const Case& row : cases) got.push_back({row.score, row.mass});
        CHECK(std::is_sorted(cases.begin(), cases.end(), lower_score));
        std::sort(expected.begin(), expected.end());
        std::sort(got.begin(), got.end());
        CHECK(got == expected);
    }
    CHECK(order_cases(0, [](int) { return Case{0, 0}; }).empty());
}

TEST_CASE("two factors scale where a single power of two would overflow") {
    using modelmetrics::weighted::Scale;
    const double tiny = std::numeric_limits<double>::denorm_min();
    for (int exponent : {1473, 1, 0, -1, -624})
        for (double value : {tiny, 1., 3e-300})
            if (std::isfinite(std::ldexp(value, exponent)) && std::ldexp(value, exponent) > 1e-290)
                CHECK(Scale(exponent)(value) == std::ldexp(value, exponent));
}

TEST_CASE("counting unit rows settles to the weighted calibration sums") {
    using namespace modelmetrics;
    std::vector<double> edges(41);
    for (int i = 0; i <= 40; ++i) edges[i] = i / 40.;
    for (int size : {1, 10, 33, 40}) {
        std::vector<double> cut(edges.begin(), edges.begin() + size);
        cut.push_back(1);
        Calibration counted(cut.data(), size), weighed(cut.data(), size);
        for (int i = 0; i < 500; ++i) {
            const double p = (i * 37 % 101) / 100.;
            counted.count(i % 3 == 0, p);
            weighed.add(i % 3 == 0, p, 1);
        }
        counted.settle();
        CHECK(counted.ece() == weighed.ece());
        CHECK(counted.oe() == weighed.oe());
        for (int b = 0; b < size; ++b) {
            CHECK(counted[b].rows == weighed[b].rows);
            CHECK(counted[b].weight.value() == weighed[b].weight.value());
            CHECK(counted[b].observed.value() == weighed[b].observed.value());
        }
    }
}

TEST_CASE("an area is the same through every route and with the classes swapped") {
    using namespace modelmetrics;
    std::mt19937_64 random(24);
    for (int trial = 0; trial < 300; ++trial) {
        const int n = 2 + static_cast<int>(random() % (trial % 3 ? 40 : 3000));
        std::vector<double> x(n), negated(n), equal(n), w(n), whole;
        std::vector<int> y(n);
        for (int i = 0; i < n; ++i) {
            x[i] = static_cast<double>(random() % 50) / 7;
            negated[i] = -x[i];
            y[i] = i < 2 ? i : random() % 3 == 0;
            w[i] = i < 2 ? 1 : static_cast<double>(random() % 4);
            equal[i] = w[i] > 0 ? 3 : 0;
        }
        const Others<const int*> swapped = {y.data()};
        const double plain = pair_area(y.data(), x.data(), nullptr, n);
        CHECK(pair_area(swapped, x.data(), nullptr, n) == pair_area(y.data(), negated.data(), nullptr, n));
        CHECK(pair_area(swapped, x.data(), nullptr, n) == Approx(1 - plain).epsilon(1e-14));
        CHECK(pair_area(swapped, x.data(), w.data(), n) ==
              Approx(pair_area(y.data(), negated.data(), w.data(), n)).epsilon(1e-14));
        // Repeat each row by its weight, and drop the rows without any.
        std::vector<double> repeated, kept;
        std::vector<int> repeated_y, kept_y;
        for (int i = 0; i < n; ++i) for (int j = 0; j < w[i]; ++j) {
            repeated.push_back(x[i]);
            repeated_y.push_back(y[i]);
            if (j) continue;
            kept.push_back(x[i]);
            kept_y.push_back(y[i]);
        }
        CHECK(pair_area(y.data(), x.data(), w.data(), n) ==
              Approx(pair_area(repeated_y.data(), repeated.data(), nullptr, static_cast<int>(repeated.size()))).epsilon(1e-14));
        CHECK(pair_area(y.data(), x.data(), equal.data(), n) ==
              pair_area(kept_y.data(), kept.data(), nullptr, static_cast<int>(kept.size())));
    }
    const int y[] = {0, 1, 1};
    const double x[] = {1, std::numeric_limits<double>::quiet_NaN(), 2};
    CHECK_THROWS_AS(pair_area(y, x, nullptr, 3), std::invalid_argument);
    const int code[] = {2, 1, 2, 3};
    const Members second = {code, 2};
    CHECK((second[0] && !second[1] && second[2] && !second[3]));
}

TEST_CASE("every task runs once on any number of workers", "[workers]") {
    using namespace modelmetrics;
    for (int workers : {0, 1, 2, 4, 8, 30}) for (int n : {0, 1, 2, 7, 1000}) {
        std::vector<int> count(n);
        std::vector<char> home(n);
        const auto here = std::this_thread::get_id();
        std::atomic<int> astray(0);
        run_tasks(n, workers, [&](int i, bool main) {
            ++count[i];
            if (main != (std::this_thread::get_id() == here)) ++astray;
        });
        CHECK(std::count(count.begin(), count.end(), 1) == n);
        CHECK(astray == 0);
    }
}

TEST_CASE("the first exception reaches the caller after every worker ends", "[workers]") {
    using namespace modelmetrics;
    for (int workers : {1, 2, 8}) for (int bad : {0, 500, 999}) {
        std::atomic<int> running(0), done(0);
        auto task = [&](int i, bool) {
            ++running;
            const struct Leave { std::atomic<int>& running; ~Leave() { --running; } } leave = {running};
            if (i == bad) throw std::invalid_argument("bad group");
            ++done;
        };
        CHECK_THROWS_WITH(run_tasks(1000, workers, task), "bad group");
        CHECK(running == 0);
        CHECK(done < 1000);
    }
}

TEST_CASE("workers take no new tasks after an error", "[workers]") {
    // The other tasks wait for the error and then take a while, so a worker
    // that carried on would need a second for the rest.
    for (int workers : {2, 4}) {
        std::atomic<bool> failed(false);
        std::atomic<int> done(0);
        CHECK_THROWS_WITH(modelmetrics::run_tasks(1000, workers, [&](int i, bool) {
            if (i == 0) {
                failed = true;
                throw std::invalid_argument("bad group");
            }
            while (!failed) std::this_thread::yield();
            std::this_thread::sleep_for(std::chrono::milliseconds(1));
            ++done;
        }), "bad group");
        CHECK(done < 500);
    }
}

namespace {
// Starts two threads, then reports that the system has none left.
struct Scarce {
    static int left;
    std::thread thread;
    template<class... Args> explicit Scarce(Args&&... args) {
        if (!left--) throw std::system_error(std::make_error_code(std::errc::resource_unavailable_try_again));
        thread = std::thread(std::forward<Args>(args)...);
    }
    void join() { thread.join(); }
};
int Scarce::left = 0;
}

TEST_CASE("the work is finished if the system refuses a thread", "[workers]") {
    for (int left : {0, 1, 2}) {
        Scarce::left = left;
        std::vector<int> count(5000);
        modelmetrics::run_tasks<Scarce>(5000, 8, [&](int i, bool) { ++count[i]; });
        CHECK(std::count(count.begin(), count.end(), 1) == 5000);
    }
}

TEST_CASE("workers score groups with the same bits as one thread", "[workers]") {
    using namespace modelmetrics;
    std::mt19937_64 random(8);
    std::uniform_real_distribution<double> u;
    const int n = 60000, groups = 37;
    std::vector<double> x(n), w(n), y(n);
    for (int i = 0; i < n; ++i) {
        x[i] = u(random);
        y[i] = u(random) < x[i];
        w[i] = u(random) + .1;
    }
    auto run = [&](int workers) {
        std::vector<double> out(3 * groups);
        run_tasks(groups, workers, [&](int g, bool) {
            const int first = n / groups * g, size = n / groups;
            Residuals gaps(false, true, false);
            for (int s = 0; s < size; s += block_rows)
                gaps.add(&y[first + s], &x[first + s], &w[first + s], std::min(block_rows, size - s));
            out[3 * g] = pair_area(&y[first], &x[first], nullptr, size);
            out[3 * g + 1] = pair_area(&y[first], &x[first], &w[first], size);
            out[3 * g + 2] = gaps.square.mean(1);
        });
        return out;
    };
    const std::vector<double> one = run(1);
    for (int workers : {2, 4, 8}) for (int again = 0; again < 5; ++again) CHECK(run(workers) == one);
}

TEST_CASE("small work stays on one thread", "[workers]") {
    using namespace modelmetrics;
    CHECK(worker_count(1, 100, 1e9) == 1);
    CHECK(worker_count(8, 1, 1e9) == 1);
    CHECK(worker_count(8, 3, 1e9) == 3);
    CHECK(worker_count(8, 100, 1e9) == 8);
    CHECK(worker_count(8, 100, 2 * rows_per_worker - 1) == 1);
    CHECK(worker_count(8, 100, 2 * rows_per_worker) == 2);
    CHECK(worker_count(8, 100, 5.5 * rows_per_worker) == 5);
    CHECK(worker_count(8, 0, 0) == 1);
}
