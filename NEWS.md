# cjrank 0.3.0

New tools implementing the depth diagnostic: how many ranks of a ranked-choice
conjoint should be pooled, and what to do when deep ranks decay.

* `cj_depth_diagnostic()` computes the three-part depth diagnostic — the
  sensitivity contrast between top-choice-only and full-expansion AMCEs, the
  accompanying SE ratio, and the deep-stage shrinkage ratio on the
  exploded-logit (Plackett–Luce) scale — with optional cluster-bootstrap
  confidence intervals.
* `cj_depth_benchmark()` simulates the diagnostic's sampling distribution
  under *perfectly faithful ranking*, calibrated to the data's own stage-1
  choices (optionally by respondent types, e.g. partisanship). Because
  preference heterogeneity alone pushes the shrinkage ratio below one, the
  observed value must be read against this band, not against 1. A `gamma`
  argument simulates decay of known size for power/design planning.
* `expand_ranks()` now tags every pair with its `depth` (the rank of the
  pair's winning profile) and gains a `max_depth` argument for truncated
  expansion — the remedy when the diagnostics flag deep-rank decay.
  Rank values are now compared numerically rather than lexically, fixing a
  latent mis-ordering for character ranks at K >= 10.
* `cj_test_consistency()` gains optional `depth` and `adjacent` arguments:
  violation rates broken out by the probed pair's depth and adjacency, plus
  logistic trend tests of depth with and without the adjacency control
  (near-indifference concentrates reversals on adjacent pairs even under
  faithful ranking; only a depth effect surviving the control indicates
  genuine decay).
* `cj_sim_ranked()` simulates ranked-choice conjoint data from a two-type
  Plackett–Luce model, with optional stagewise noise decay.
* Internal exploded-logit Newton solver (used by the diagnostic, bootstrap,
  and benchmark) is validated against `survival::clogit()` in the test suite.

# cjrank 0.2.0

* `lookup_by_row()` added: vectorized column lookup replacing the slow
  rowwise pattern.
* `cj_boot_importance()` bug fix (`tryCatch` + `tapply` instead of
  `aggregate`).
* `expand_ranks()` optimized (`split()` instead of `mapply` with repeated
  subsetting).
