# Draft Atorus follow-up

**Unsent.** Tyler Hunt should review this separately from any CRAN submission. Use the existing correspondence thread if one exists. Keep credentials, private correspondence and customer material out of the public record.

**Subject — ModelMetrics fitted classification error and OpenVal reassessment**

Hello OpenVal team,

We reproduced a fitted classification error in ModelMetrics 1.2.2.2 using a synthetic binomial model. Two decisions out of eight were wrong. The explicit-label call returned 0.25, while the fitted-model call returned 1.

Our 1.2.2.3 maintenance candidate returns 0.25 for both calls. We also compared four other binary model adapters against independently extracted decisions and added explicit errors for unsupported models. The candidate is under internal review.

Could you confirm the ModelMetrics version and environment you evaluated, the model class, event definition and cutoff, and whether any other findings remain open? If you can share an approved synthetic example, we would like to compare it with ours. Please omit confidential inputs.

Your [future package list](https://www.atorusresearch.com/openval/openval-packages/) mentions ModelMetrics for OpenVal2027.03.00. Could you confirm the current review status, eligible snapshot, supported environments and evidence needed to request reassessment? After release we can provide the exact CRAN source, digest, tag, test results and recalculation guidance.

Thank you,

Tyler Hunt
