# cjrank

Analysis Tools for Ranked-Choice Conjoint Experiments

## Overview

`cjrank` provides tools for analysing ranked-choice conjoint (RCC) experiments, where respondents rank multiple profiles rather than selecting a single preferred option.

Key features:

- Expand rank orderings into pairwise comparisons
- Estimate average marginal component effects (AMCEs) with clustered standard errors
- Assess statistical efficiency across rounds
- Compute bootstrapped attribute importance scores
- Test for transitivity and independence of irrelevant alternatives (IIA) violations

## Installation

You can install the development version from GitHub:

```r
# install.packages("devtools")
devtools::install_github("tsrobinson/cjrank")
```

## License

MIT
