# Development roadmap

Ideas for later versions of sced, with the reasons for them. Nothing
here is promised or scheduled. Finished work is in
[NEWS.md](https://ianhussey.github.io/sced/NEWS.md).

## Counts and percentages

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
assumes normally distributed errors. Counts and percentages are common
outcomes in this field, and the documentation says little about when the
model is unsuitable for them.

**What is known**

- Guidance favours generalized multilevel models for these outcomes ([Li
  et al., 2025](https://doi.org/10.1037/met0000607); [Van den Noortgate
  & Onghena, 2024](https://doi.org/10.5334/pb.1307)). Li et
  al. recommend negative binomial models, or models with a random effect
  for each observation, if scores vary more than a Poisson or binomial
  model expects.
- [Li and Luo (2025)](https://doi.org/10.1080/00273171.2025.2561945)
  simulated counts with a linear model like sced’s. The immediate effect
  was unbiased only if the trend did not change in phase B. They warn
  that the residual standard deviation is not valid for counts, which
  would affect sced’s standardized changes.
- The unstandardized change can still be sound. In one small simulation
  of our own, with about 6 events per timepoint that fell at once by
  70%, sced’s estimates and intervals were fine. Rare events and many
  zeros were not tested, and problems are more likely there.
- The count models that Li and Luo recommend were fitted in SAS, because
  glmmTMB had no small-sample correction.

**To do**

Explain in the documentation when not to use the model, and point to
alternatives. (Small)

Warn against the standardized changes for counts. (Small)

Add a log response ratio for each participant to
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
[Ferron et al. (2026)](https://doi.org/10.1007/s40614-026-00516-1)
recommend it for outcomes with a true zero. (Small)

Simulate rare events and percentages near 0 or 100. (Small)

Generalized multilevel models with an inference that suits few
participants. This may be better left to other packages. (Large)

## Comparing models

[Manolov and Moeyaert
(2025)](https://doi.org/10.1007/s10864-025-09593-9) advise choosing the
main model from theory, and then reporting whether other reasonable
models lead to a different conclusion. The app lists every model that
the user looked at. In R, users have to fit the models and combine the
results themselves.

Add a function that shows the results of several models in one table,
e.g., with different `time` and `effect` options. The planned model
comes first and is marked. No model is named as the best, because fit is
a poor guide in small studies: [in our
simulations](https://ianhussey.github.io/sced/articles/multilevel-models.html#choose-the-model-in-advance),
the AIC preferred the wrong model in 17-43% of studies with an effect.
(Small)

## Visual analysis

Visual analysis is still described as a cornerstone that belongs in
every analysis plan ([Wolfe & Ferron,
2026](https://doi.org/10.1007/s40614-026-00522-3)), and [Kratochwill et
al. (2026)](https://doi.org/10.1016/j.jsp.2025.101528) treat statistics
as a complement to it. sced draws the plots, but does not explain how to
read them.

Add a short section to the worked example on how to read
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
for level, trend, variability, overlap, and how soon scores change. This
would also help users to notice effects that build up gradually. (Small)
