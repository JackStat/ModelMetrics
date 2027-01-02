# Maintainer drafts · unsent

Tyler Hunt should check the [version record](follow-up.md), remove any
questions already answered and verify links and recipients before use.

## Technical inquiry

Hello OpenVal team,

We reproduced fitted classification error problems on ModelMetrics 1.2.2.2.
In a [synthetic binomial example](https://github.com/JackStat/ModelMetrics/blob/abca0cfc331a2e22314ca67d4821f9e96df78b80/tools/mm-46/README.md),
two of eight decisions were wrong. Explicit labels gave 0.25 and the
fitted call gave 1. The classification tree method also used a squared
logarithmic loss. A maintenance correction is under review.

Which package and R versions, platform, model class, event and decision
rule did you assess? Could you share the expected and observed results,
any other outstanding findings and, if possible, a synthetic example?
Please omit confidential information. Our [issue tracker](https://github.com/JackStat/ModelMetrics/issues)
accepts public reproductions.

Is the planned March entry still active? Which version and snapshot are in
scope, and could a corrected patch qualify? What evidence, supported
environments and customer request, if any, are needed for reassessment?

Thank you,

Tyler Hunt

## After publication

Prepare a fresh copy for each released correction and for 2.0. Replace all
bracketed fields and verify the linked material first.

Hello OpenVal team,

Could you reassess ModelMetrics [exact version] for [edition]? The
[CRAN source URL] has SHA-256 [digest] and corresponds to [tag and commit].
[Methods] previously produced [old results] under [conditions]. This release
produces [verified results]. Users should [recalculation or migration steps].

[Evidence index] includes installation instructions, runnable cases,
platform checks, downstream results, limitations and maintenance contacts.
Does this version resolve the reported findings? Please confirm remaining
issues, the eligible snapshot and the scope of any decision.

Thank you,

Tyler Hunt

## Optional caret note

Revisit [the original workload](https://github.com/topepo/caret/issues/1538)
and [the merged change](https://github.com/topepo/caret/pull/1539) after the
public interface stabilizes. First repeat [MM-50](../mm-50/README.md) on
the exact reviewed revision, including tiny weights, ties, undefined metrics,
single cutoffs, timings and memory. Attach the updated scripts and results.
Avoid comparisons across routes doing different work.

Hello caret maintainers,

We used the threshold reporting example to test a grouped implementation.
[Versioned reproduction] includes a seeded 500-row binomial GLM, saved
out-of-fold probabilities, ten folds and 99 cutoffs. Class1 is the event.
We used strict greater-than decisions and averaged each metric across folds
with defined results. Fitting is timed separately.

[Results] shows agreement, differences and resource use for each workload.
I maintain the reproducer and will track compatibility reports in our
[issue tracker](https://github.com/JackStat/ModelMetrics/issues). Are there
other threshold or resampling cases that would be useful to test?

Thank you,

Tyler Hunt
