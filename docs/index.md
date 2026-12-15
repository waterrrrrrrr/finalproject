# finalproject

**BST260 Final Project**

**Author:** Jialan Yang

This repository contains two observational studies using NHANES teaching
data and a bundled RAND-derived firearm-law dataset. The analyses
describe associations and recorded legislative-entry patterns; they do
not estimate causal effects.

## Studies

### Study 1: Physical Activity and Pulse Rate

The NHANES study asks whether physical activity participation and weekly
activity frequency are associated with measured pulse rate among adults
aged 19–40. In the 1,870-person unique-ID analysis, active participants
had an adjusted mean pulse 3.04 bpm lower than inactive participants
(95% CI, −4.12 to −1.97). In the 571 active participants with valid
frequency data from 2009–10, each additional reported activity day was
associated with 0.63 bpm lower pulse (95% CI, −1.13 to −0.13). These are
observational associations. Frequency results also include a separately
labeled exploratory analysis using `NHANESraw`.

![Unadjusted measured pulse by weekly activity frequency; labels show
group sample sizes and bars show 95% confidence
intervals.](articles/nhanes-analysis_files/figure-html/fig-pulse-frequency-1.png)

Unadjusted measured pulse by weekly activity frequency; labels show
group sample sizes and bars show 95% confidence intervals.

### Study 2: Regional and Temporal Firearm-Legislation Patterns

The RAND study asks how recorded restrictive and permissive entries
varied by region and time from 2000 to 2024. Among 550 eligible entries,
71.6% were coded restrictive. The share was 90.5% in the Northeast and
82.2% in the West, compared with 56.9% in the South and 54.7% in the
Midwest. In the period-adjusted model, the Northeast and West odds
ratios relative to the Midwest were 7.08 and 3.31. These summarize
selected database entries, not all laws or current policy.

![Restrictive-entry percentage by region and five-year period; cell
labels show entry
counts.](articles/rand-analysis_files/figure-html/fig-rand-heatmap-static-1.png)

Restrictive-entry percentage by region and five-year period; cell labels
show entry counts.

The local `gunleg.rda` file is a teaching snapshot whose exact upstream
RAND release has not been confirmed. A database entry is not necessarily
a unique law. Neither study measures causal effects; the RAND analysis
does not measure current state policy, and measured pulse is not a
complete measure of cardiovascular health.

## Reports and Data Documentation

- [Research
  proposal](https://waterrrrrrrr.github.io/finalproject/articles/proposal.html)
  ·
  [source](https://github.com/waterrrrrrrr/finalproject/blob/project-cleanup-dec14/vignettes/proposal.qmd)
- Study 1: [rendered
  report](https://waterrrrrrrr.github.io/finalproject/articles/nhanes-analysis.html)
  · [Quarto
  source](https://github.com/waterrrrrrrr/finalproject/blob/project-cleanup-dec14/vignettes/nhanes-analysis.qmd)
- Study 2: [rendered
  report](https://waterrrrrrrr.github.io/finalproject/articles/rand-analysis.html)
  · [Quarto
  source](https://github.com/waterrrrrrrr/finalproject/blob/project-cleanup-dec14/vignettes/rand-analysis.qmd)
- [NHANES package
  documentation](https://cran.r-project.org/package=NHANES)
- [RAND State Firearm Law Database methods
  report](https://doi.org/10.7249/TLA243-2-v4)
- [Exercise and resting heart rate systematic
  review](https://doi.org/10.3390/jcm7120503)

## Reproducibility

The package requires R 4.5 or later. Install the package dependencies,
including the suggested packages used by the analyses and vignettes,
then run the checks from the repository root:

``` r
devtools::install_deps(dependencies = TRUE)
devtools::test()
devtools::check()
```

The analysis scripts regenerate the phase-specific outputs under
`results/`:

``` sh
Rscript inst/scripts/nhanes-phase1a.R
Rscript inst/scripts/nhanes-phase1b.R
Rscript inst/scripts/nhanes-phase1c.R
Rscript inst/scripts/rand-phase2a.R
Rscript inst/scripts/rand-phase2b.R
```

Render either report with Quarto, or rebuild the local pkgdown site
after the package check:

``` sh
quarto render vignettes/nhanes-analysis.qmd --to html
quarto render vignettes/rand-analysis.qmd --to html
```

``` r
pkgdown::build_site()
```

## AI Use

AI assistance is disclosed in the proposal and study reports. The
student is responsible for reviewing the methods, calculations,
interpretations, and submitted work under the course policy.
