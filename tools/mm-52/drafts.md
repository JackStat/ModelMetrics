# Maintainer drafts · unsent

Tyler Hunt should check the [version record](follow-up.md), remove any
questions already answered and verify links and recipients before use.

## Technical inquiry

**Subject — ModelMetrics fitted classification error and OpenVal2027.03.00**

Hello OpenVal team,

Thank you for documenting the fitted classification error in your
[November case study](https://www.atorusresearch.com/real-package-validation-beyond-cran/).
I maintain ModelMetrics and reproduced the symptom on CRAN 1.2.2.2.
In a [synthetic binomial example](https://github.com/JackStat/ModelMetrics/blob/abca0cfc331a2e22314ca67d4821f9e96df78b80/tools/mm-46/README.md),
two of eight decisions were wrong when the probability of class 1 had
to exceed 0.5. Explicit labels gave 0.25 and the fitted call gave 1.
A maintenance candidate gives 0.25 for both calls and is still under review.

Could you share a sanitized reproduction of your original example, including
the package and R versions, platform, model class, event, cutoff, treatment
of ties and expected and observed results? Please omit confidential data.
I monitor the maintainer mailbox and our [issue tracker](https://github.com/JackStat/ModelMetrics/issues).

Is the [planned March entry](https://www.atorusresearch.com/openval/openval-packages/)
still active? Which package version is in the snapshot, and could a
corrected patch qualify for March or June? If those windows are closed,
which snapshot is next? Please let me know of any outstanding findings,
evidence requirements or customer request needed for reassessment.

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
