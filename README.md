# finalproject

**BST260 Final Project**

**Author:** Jialan Yang

## Project Overview

This project presents two observational studies using NHANES teaching data and a RAND-derived firearm-law dataset. The first investigates the association between physical activity and measured pulse in young adults, while the second examines geographic and temporal variation in recorded firearm legislative changes.

Although the studies address different scientific questions, they share a methodological focus: defining observational units, assessing data reliability, choosing appropriate analytical methods, and evaluating robustness. Both combine descriptive statistics and regression modeling with sensitivity analyses, and communicate how these choices shape scientific conclusions in transparent, reproducible reports.

## Studies

### Study 1: Physical Activity and Pulse Rate

**Research question.** Is physical activity participation associated with lower measured pulse among adults aged 19–40, and is weekly activity frequency associated with pulse among physically active participants? Previous research suggests that regular exercise may reduce resting heart rate ([Reimers et al., 2018](https://doi.org/10.3390/jcm7120503)), motivating an examination of these associations in the NHANES teaching datasets.

**Analytical approach.** An audit identified repeated participant IDs and inconsistencies in activity-day values between NHANES and NHANESraw. The primary participation analysis therefore used unique participants, while the primary frequency analysis was restricted to the 2009–2010 survey cycle. Linear regression models adjusted for age, sex, and race/ethnicity, with additional sensitivity analyses assessing BMI adjustment, resampling, and exploratory frequency values matched from NHANESraw.

**Key results.** Among 1,870 unique participants in the primary participation analysis, physically active participants had an adjusted mean measured pulse 3.04 bpm lower than inactive participants (95% CI, −4.12 to −1.97). Among 571 active participants in the primary frequency analysis, each additional reported activity day per week was associated with 0.63 bpm lower measured pulse (95% CI, −1.13 to −0.13).

**Findings.** The estimated participation association remained negative across the examined sensitivity analyses. These findings are consistent with an association between physical activity and lower measured pulse, while demonstrating how data reliability and the definition of observational units influence statistical analysis. The cross-sectional design does not establish a causal effect.

<figure>
<img src="https://raw.githubusercontent.com/waterrrrrrrr/finalproject/project-cleanup-dec14/docs/images/homepage-nhanes-frequency.png" alt="Unadjusted mean measured pulse by reported activity days per week among active participants in the 2009–2010 survey cycle; error bars show 95% confidence intervals and x-axis labels show group sample sizes." style="display: block; max-width: 100%; height: auto;">
<figcaption><em>Figure 1. Unadjusted mean pulse by reported activity days per week among active participants in the 2009–2010 survey cycle. Error bars show 95% confidence intervals; labels indicate group sample sizes.</em></figcaption>
</figure>

**[Read the full NHANES study →](https://waterrrrrrrr.github.io/finalproject/articles/nhanes-analysis.html)**

### Study 2: Regional and Temporal Firearm-Legislation Patterns

**Research question.** How did restrictive and permissive firearm legislative entries vary across U.S. regions and over time from 2000 to 2024? Understanding geographic variation in recorded legislative changes requires attention to the composition of legal records and the units used for regional comparisons.

**Analytical approach.** The study examined eligible legislative entries from all 50 states using regional proportions, five-year period summaries, and logistic regression. State-clustered inference was used where applicable, and separation in the law-class-adjusted model was addressed through mean bias reduction. Entry-weighted, equally state-weighted, and leave-one-state-out analyses assessed the sensitivity of regional comparisons.

**Key results.** Among 550 eligible entries, 71.6% were coded restrictive. The restrictive share was highest in the Northeast (90.5%) and West (82.2%), compared with the South (56.9%) and Midwest (54.7%). After adjustment for five-year periods, the restrictive-versus-permissive odds were higher in the Northeast (OR = 7.08) and West (OR = 3.31) relative to the Midwest.

**Findings.** Legislative-entry composition varied substantially across regions without a uniform temporal trend. The restrictive shares in the Midwest and South were lower in 2005–2009 (26.7% and 31.6%, respectively) than in 2000–2004. The Northeast and West remained the two highest-ranked regions under both entry-weighted and equally state-weighted summaries. Equal state weighting reduced the West's restrictive share by approximately 18.3 percentage points, from 82.2% to 63.9%, and the relative ordering of the South and Midwest was sensitive to weighting and individual state contributions. These findings describe recorded legislative entries, not current legal strictness or policy effectiveness.

<figure>
<img src="https://raw.githubusercontent.com/waterrrrrrrr/finalproject/project-cleanup-dec14/docs/images/homepage-rand-heatmap.png" alt="Restrictive-entry percentages by U.S. region and five-year period; cell labels show percentages and eligible entry counts, and asterisks identify cells with fewer than 20 entries." style="display: block; max-width: 100%; height: auto;">
<figcaption><em>Figure 2. Restrictive-entry percentages by region and five-year period. Cell labels show percentages and entry counts; asterisks indicate N &lt; 20.</em></figcaption>
</figure>

**[Read the full RAND study →](https://waterrrrrrrr.github.io/finalproject/articles/rand-analysis.html)**

## Study Limitations

Both studies rely on educational datasets and observational analyses. The NHANES teaching sample is not treated as nationally representative, and measured pulse does not provide a comprehensive measure of cardiovascular health. The exact upstream RAND release corresponding to the bundled teaching dataset has not been confirmed, and legislative entries do not necessarily correspond to unique laws. The findings should therefore be interpreted within the scope of the analyzed samples and do not establish causal effects.

## Reports

- **[Research Proposal](https://waterrrrrrrr.github.io/finalproject/articles/proposal.html)** · [Quarto source](https://github.com/waterrrrrrrr/finalproject/blob/main/vignettes/proposal.qmd)
- **[Physical Activity and Pulse Rate in Young Adults](https://waterrrrrrrr.github.io/finalproject/articles/nhanes-analysis.html)** · [Quarto source](https://github.com/waterrrrrrrr/finalproject/blob/main/vignettes/nhanes-analysis.qmd)
- **[Regional and Temporal Patterns of U.S. Firearm Legislative Changes, 2000–2024](https://waterrrrrrrr.github.io/finalproject/articles/rand-analysis.html)** · [Quarto source](https://github.com/waterrrrrrrr/finalproject/blob/main/vignettes/rand-analysis.qmd)

## Data Sources

- [CDC National Health and Nutrition Examination Survey (NHANES)](https://www.cdc.gov/nchs/nhanes/index.html)
- [NHANES R package documentation](https://cran.r-project.org/package=NHANES)
- [RAND State Firearm Law Database and methodology documentation](https://www.rand.org/pubs/tools/TLA243-2-v4.html)

## Selected References

- Reimers, Anne Kerstin, Guido Knapp, and Carl-Detlev Reimers. (2018). [Effects of exercise on the resting heart rate: A systematic review and meta-analysis of interventional studies](https://doi.org/10.3390/jcm7120503).
- Siegel, Michael, Molly Pahn, Ziming Xuan, Craig S. Ross, Sandro Galea, Bindu Kalesan, Eric Fleegler, and Kristin A. Goss. (2017). [Firearm-related laws in all 50 US states, 1991–2016](https://doi.org/10.2105/AJPH.2017.303701).
- Kenter, Robert C., Martin K. Mayer, and John C. Morris. (2022). [Explaining state differences in firearm legislation: A South/non-South analysis](https://doi.org/10.1111/ssqu.13193).

## Reproducibility

### Installation

The package requires R 4.5 or later. Quarto is required to render the research reports and rebuild the pkgdown website. If `devtools` is not installed, install it first with `install.packages("devtools")`. Then install the package and its dependencies from GitHub:

```r
devtools::install_github(
  "waterrrrrrrr/finalproject",
  dependencies = TRUE
)
```

### Reproduce the Analyses

Clone the repository, install the analysis dependencies from the repository root, and then run the scripts. The script paths require a source checkout; installing the package alone does not provide this working-directory layout. Generated analytical outputs are saved under `results/`.

```bash
git clone https://github.com/waterrrrrrrr/finalproject.git
cd finalproject
```

```r
devtools::install_deps(dependencies = TRUE)
```

Then run:

```bash
Rscript inst/scripts/nhanes-phase1a.R
Rscript inst/scripts/nhanes-phase1b.R
Rscript inst/scripts/nhanes-phase1c.R
Rscript inst/scripts/rand-phase2a.R
Rscript inst/scripts/rand-phase2b.R
```

### Build and Validate the Website

From the repository root, install dependencies, run the package tests and check, and rebuild the website:

```r
devtools::install_deps(dependencies = TRUE)
devtools::test()
devtools::check()
pkgdown::build_site()
```

The analytical reports and website are generated from the R package, Quarto source files, and bundled datasets.

## AI Use

ChatGPT (web) and OpenAI Codex assisted with project planning, data and methods discussions, coding and debugging, analysis implementation, testing, visualization, interpretation discussions, and drafting and integrating the proposal, reports, and website. The final audit used Codex to investigate the regional stacked-bar and Plotly heatmap defects, update related plots and reports, and run tests, package checks, and site validation. The [proposal](https://waterrrrrrrr.github.io/finalproject/articles/proposal.html), [NHANES report](https://waterrrrrrrr.github.io/finalproject/articles/nhanes-analysis.html), and [RAND report](https://waterrrrrrrr.github.io/finalproject/articles/rand-analysis.html) provide detailed disclosures of tools, scope, and representative prompts. The student is responsible for confirming understanding, accuracy, and course-policy compliance before submission.
