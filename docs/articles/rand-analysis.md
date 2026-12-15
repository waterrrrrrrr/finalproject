# Regional and Temporal Patterns of U.S. Firearm Legislative Changes, 2000–2024

## Abstract

This observational analysis describes 550 firearm legislative-entry
records in the bundled RAND-derived `gunleg` teaching dataset, covering
all 50 states and effective years 2000–2024. Overall, 71.6% of eligible
entries were coded restrictive. We summarized regional and temporal
composition and fit four logistic regression models comparing regional
odds with the Midwest. Models 1–3 use state-clustered HC1 standard
errors; the law-class-adjusted fourth model uses mean bias reduction
after formal separation was detected. The entry-weighted restrictive
share was highest in the Northeast (90.5%) and West (82.2%). The
Northeast and West remained the highest-ranked regions under
entry-weighted and equally state-weighted summaries, while South–Midwest
ordering was sensitive to weighting and individual state contributions.
From 2000–04 to 2005–09, the restrictive share fell in the Midwest
(76.5% to 26.7%) and South (78.9% to 31.6%). Northeast shares remained
high (85.2%–100.0% across periods), while West shares exceeded 80% in
every period from 2010 through 2024. There was no uniform monotonic
trend across regions. Findings describe classified entries, not unique
laws, current policy stringency, or policy effects; the exact release
represented by the local teaching file is unverified.

## 1 Motivation: Geographic Variation in Firearm Legislation

### 1.1 Scientific Background

State firearm legislation varies across policy topics and over time, and
comparative research depends on clearly defined and consistently coded
legal records. Prior studies have documented substantial state-level
variation while noting that classifications and unit definitions matter
for comparisons ([Siegel et al. 2017](#ref-siegel2017); [Kenter et al.
2022](#ref-kenter2022)). RAND developed its state firearm-law database
to support longitudinal description and research, with documentation
explaining its methods and policy definitions ([Hoch et al.
2026](#ref-hoch2026)). Geographic summaries can therefore describe how
the composition of selected legislative entries differs across regions
without implying that one policy direction is inherently preferable or
that a pattern measures policy effectiveness.

### 1.2 Research Objectives

This study asks how the proportion of RAND-coded restrictive versus
permissive firearm legislative entries varied across four U.S. regions
from 2000 through 2024, how that composition changed across five-year
periods, and whether regional associations persisted after accounting
for time and law class. A secondary objective is to assess whether
conclusions depend on weighting each legislative entry equally or each
state equally, and whether one state’s exclusion materially changes the
descriptive regional summaries.

## 2 Data: Legislative Records and Study Scope

### 2.1 Data Provenance

The analysis uses `gunleg`, a data frame bundled with the `finalproject`
teaching package. Its package documentation identifies RAND’s State
Firearm Law Database as the upstream source and links to RAND’s methods
report ([Hoch et al. 2026](#ref-hoch2026)). The RAND webpage currently
describes the report and a Version 6.0 supporting database, but the
repository’s local `gunleg.rda` has no manifest or download record
establishing that it corresponds exactly to Version 6.0; this report
does not assign it that release. RAND documents that its database
represents selected policy classes and legislative information rather
than every law in every jurisdiction. This analysis uses the local
teaching snapshot and does not download or alter upstream data.

### 2.2 Eligibility Criteria

The source file contains 1902 rows and 23 columns. We retained entries
for the 50 states with effective years 2000–2024 and classifiable
effects, law classes, and identifiers. The District of Columbia was
excluded because the approved scope is the 50 states and the helper maps
states to the four Census regions; records outside the year window were
excluded to match the stated study period. These rules produced 550
entries across 50 states. The observational unit is one database
legislative entry, not one independent law, bill, or state.

### 2.3 Variable Definitions

Code

``` r
variables <- data.frame(
  Role = c("Outcome", "Geography", "Time", "Time grouping", "Policy category", "Entry type", "Identifier"),
  Field = c("Effect / Restrictive", "State → Region", "Effective.Date.Year", "Period", "Law.Class", "Type.of.Change", "Law.ID"),
  Definition = c(
    "RAND-coded direction relative to the preceding legal regime; Restrictive = 1, Permissive = 0.",
    "State assigned to Northeast, Midwest, South, or West; North Central is labeled Midwest.",
    "Effective year, restricted to 2000–2024; centered at 2012 in the linear-year model.",
    "Five-year groups: 2000–04, 2005–09, 2010–14, 2015–19, and 2020–24.",
    "RAND-coded firearm-law class; included as a categorical covariate only in Model 4.",
    "Implementation, modification, or repeal as recorded in the teaching file.",
    "Database entry identifier used for duplicate-record checks."
  ), check.names = FALSE
)
show_tbl(variables)
```

| Role | Field | Definition |
|----|----|----|
| Outcome | Effect / Restrictive | RAND-coded direction relative to the preceding legal regime; Restrictive = 1, Permissive = 0. |
| Geography | State → Region | State assigned to Northeast, Midwest, South, or West; North Central is labeled Midwest. |
| Time | Effective.Date.Year | Effective year, restricted to 2000–2024; centered at 2012 in the linear-year model. |
| Time grouping | Period | Five-year groups: 2000–04, 2005–09, 2010–14, 2015–19, and 2020–24. |
| Policy category | Law.Class | RAND-coded firearm-law class; included as a categorical covariate only in Model 4. |
| Entry type | Type.of.Change | Implementation, modification, or repeal as recorded in the teaching file. |
| Identifier | Law.ID | Database entry identifier used for duplicate-record checks. |

Table 1: Study variables and operational definitions.

## 3 Reliability: Coverage and Classification

### 3.1 Record Integrity

No exact duplicate rows or repeated `Law.ID` values were found in the
source file: respectively 0 and 0 repeated-ID rows across 0 repeated
identifiers. Shared state–year–law-class combinations were more common:
359 such keys involved 889 entries. The records within these
combinations were retained because they have distinct database entries;
a repeated combination alone does not show duplication. Duplicate checks
establish internal uniqueness of the supplied identifiers and rows, not
independent legal events or correspondence to every underlying statute.

### 3.2 Geographic and Temporal Coverage

Code

``` r
flow_display <- data.frame(
  `Selection stage` = c("Source records", "After restricting to the 50 states", "After restricting effective year to 2000–2024", "Final records with valid effect, class, and identifier"),
  `Records retained` = c(flow$records_retained[1], flow$records_retained[2], flow$records_retained[3], tail(flow$records_retained, 1)),
  `Records excluded at stage` = c(0L, flow$excluded_at_stage[2], flow$excluded_at_stage[3], sum(flow$excluded_at_stage[4:6])),
  check.names = FALSE
)
show_tbl(flow_display, digits = 0)
```

| Selection stage | Records retained | Records excluded at stage |
|----|----|----|
| Source records | 1902 | 0 |
| After restricting to the 50 states | 1845 | 57 |
| After restricting effective year to 2000–2024 | 550 | 1295 |
| Final records with valid effect, class, and identifier | 550 | 0 |

Table 2: Sample selection from the bundled source file.

Code

``` r
change_counts <- as.data.frame(table(factor(d$Type.of.Change, levels = c("Implement", "Modify", "Repeal"))), stringsAsFactors = FALSE)
names(change_counts) <- c("Change type", "Entries")
coverage <- data.frame(
  Measure = c("Source records", "Source year range", "Eligible records", "States represented / in scope", "Eligible years", "Effect categories", "Law classes", "Exact duplicate rows", "Repeated Law.ID rows", "Repeated state–year–class keys", "Entries in repeated keys", "Missing core source fields"),
  Result = c(source_n, paste(range(suppressWarnings(as.integer(as.character(gunleg_data$Effective.Date.Year))), na.rm = TRUE), collapse = "–"),
             nrow(d), paste(length(unique(d$State)), "/ 50"), "2000–2024", "2", nlevels(d$LawClass), exact_duplicate_rows,
             repeated_law_id_rows, nrow(repeated_keys), sum(repeated_keys$Records), sum(source_missing)),
  check.names = FALSE
)
show_tbl(coverage)
```

| Measure                        | Result    |
|--------------------------------|-----------|
| Source records                 | 1902      |
| Source year range              | 1813–2025 |
| Eligible records               | 550       |
| States represented / in scope  | 50 / 50   |
| Eligible years                 | 2000–2024 |
| Effect categories              | 2         |
| Law classes                    | 20        |
| Exact duplicate rows           | 0         |
| Repeated Law.ID rows           | 0         |
| Repeated state–year–class keys | 359       |
| Entries in repeated keys       | 889       |
| Missing core source fields     | 0         |

Table 3: Integrity and coverage checks for the eligible records.

The source file spans effective years 1813–2025 and contains 57 rows
outside the 50-state scope, including the District of Columbia. After
excluding 57 out-of-scope state records, 1295 records outside 2000–2024
were removed. All 50 states are represented in the final period. The
final records comprise 345 implementations, 180 modifications, and 25
repeals.

### 3.3 Law Class Composition and Sparse Categories

There are 20 law classes. 5 have fewer than 10 eligible entries, and 8
classes contain only one observed effect direction, covering 150
entries. These are sparse-data properties rather than evidence of
incorrect source records. Eight single-effect categories generate
separation for corresponding law-class coefficients in an ordinary
maximum-likelihood model. We retain every category and entry; no law
class is dropped to make a conventional maximum-likelihood estimate
appear finite.

Code

``` r
class_table <- data.frame(
  `Law class` = display_law_class(class_summary$LawClass),
  `Total entries` = class_summary$total_entries,
  `Restrictive, n` = class_summary$restrictive_entries,
  `Permissive, n` = class_summary$permissive_entries,
  `Restrictive, %` = sprintf("%.1f%%", class_summary$restrictive_percent),
  `Observed effects` = class_summary$effect_pattern,
  check.names = FALSE
)
show_tbl(class_table, digits = 0)
```

| Law class | Total entries | Restrictive, n | Permissive, n | Restrictive, % | Observed effects |
|----|----|----|----|----|----|
| Background checks | 63 | 56 | 7 | 88.9% | Both effects |
| Carrying a concealed weapon (CCW) | 52 | 2 | 50 | 3.8% | Both effects |
| Castle doctrine | 36 | 0 | 36 | 0.0% | Permissive only |
| Child access laws | 12 | 12 | 0 | 100.0% | Restrictive only |
| Dealer license | 7 | 3 | 4 | 42.9% | Both effects |
| Firearm removal at scene of domestic violence | 20 | 20 | 0 | 100.0% | Restrictive only |
| Firearm sales restrictions | 25 | 23 | 2 | 92.0% | Both effects |
| Firearms in college/university | 23 | 15 | 8 | 65.2% | Both effects |
| Firearms in K-12 educational settings | 11 | 0 | 11 | 0.0% | Permissive only |
| Gun trafficking | 16 | 16 | 0 | 100.0% | Restrictive only |
| Local laws preempted by state | 23 | 2 | 21 | 8.7% | Both effects |
| Minimum age | 24 | 23 | 1 | 95.8% | Both effects |
| Open carry | 7 | 4 | 3 | 57.1% | Both effects |
| Permit to purchase | 8 | 4 | 4 | 50.0% | Both effects |
| Prohibited possessor | 145 | 144 | 1 | 99.3% | Both effects |
| Registration | 6 | 4 | 2 | 66.7% | Both effects |
| Required reporting of lost or stolen firearms | 25 | 25 | 0 | 100.0% | Restrictive only |
| Safety training required | 7 | 7 | 0 | 100.0% | Restrictive only |
| Untraceable firearms | 23 | 23 | 0 | 100.0% | Restrictive only |
| Waiting period | 17 | 11 | 6 | 64.7% | Both effects |

Table 4: RAND-coded effect composition within each law class.

## 4 Methodology: Regional and Temporal Analysis

### 4.1 Descriptive Association

We report counts and restrictive-entry percentages using all eligible
records in each regional or time-period denominator. A four-region by
two-effect table and Cramér’s V summarize the unadjusted association.
The Pearson chi-square statistic is shown as a descriptive reference
only because multiple entries from the same state may be correlated.
Pairwise differences are differences in observed percentages, expressed
in percentage points; they are not causal contrasts.

For region $`r`$, let $`\mathcal{E}_r`$ be its eligible entries and let
$`R_i=1`$ denote a restrictive classification. The entry-weighted
restrictive share is

``` math

\widehat p_E(r)=\frac{1}{n_r}\sum_{i\in\mathcal{E}_r}R_i.
```

### 4.2 Logistic Regression Framework

We fit four logistic regression models to the same 550 records. The
binary outcome $`R_i`$ equals 1 for a restrictive entry. The Midwest is
the reference region. Model 1 estimates regional differences without
time or law-class adjustment; Model 2 adds centered year,
$`Y_i=\text{EffectiveYear}_i-2012`$; Model 3 uses five-year period
indicators, with 2000–04 as reference; Model 4 adds law-class indicators
to Model 3 and uses mean bias reduction to address separation. The
original proposal described logistic regression generally; the detailed
specifications and separation-aware estimator were developed during the
data audit and were not preregistered. A compact form of the model is

``` math

\operatorname{logit}\{P(R_i=1\mid X_i)\}=\beta_0+\beta_{r[i]}+\boldsymbol{\gamma}^{\mathsf T}\mathbf{T}_i+\boldsymbol{\delta}^{\mathsf T}\mathbf{L}_i,
```

where the time and law-class terms are omitted in models that do not
include them. For each non-reference region, the exponentiated
coefficient is an odds ratio (OR) relative to Midwest, conditional on
the included covariates. We report 95% confidence intervals (CIs) for
regression estimates.

### 4.3 Separation and Statistical Inference

Models 1–3 use state-clustered HC1 sandwich covariance estimates with
the cluster correction and a t reference distribution with 49 degrees of
freedom ([Cameron and Miller 2015](#ref-cameronmiller2015)). The records
are nested within states and should not be treated as guaranteed
independent observations. Formal separation detection in the fourth
model identifies 8 infinite maximum-likelihood coefficients; this is
consistent with the 8 one-effect law classes. Model 4 therefore uses
mean bias reduction, which yields finite estimates in this setting
([Kosmidis and Firth 2021](#ref-kosmidisfirth2021)). Its confidence
intervals and p-values are model-based Wald quantities and do not
correct for within-state correlation. They are reported with that
limitation, not as state-cluster-robust inference.

### 4.4 Robustness Strategy

Entry-weighted and equally state-weighted proportions target different
descriptive quantities. If $`\mathcal{S}_r`$ is the set of $`S_r`$
states with eligible entries in region $`r`$, the equally state-weighted
share is

``` math

\widehat p_S(r)=\frac{1}{S_r}\sum_{s\in\mathcal{S}_r}\left(\frac{1}{n_s}\sum_{i\in s}R_i\right).
```

This is not a population-weighted or survey-weighted estimate.
Leave-one-state-out (LOO) estimates recompute each regional
entry-weighted share after excluding one state at a time; all states
remain in the main analysis. The reported LOO minimum and maximum are
sensitivity ranges, not confidence intervals. LOO checks diagnose
sensitivity of the summary and ranking, not a rule for removing
influential states.

## 5 Evidence: Geographic and Temporal Patterns

### 5.1 Regional Differences

Code

``` r
region_table <- data.frame(
  Region = as.character(region_summary$Region),
  `Restrictive entries` = region_summary$restrictive_entries,
  `Permissive entries` = region_summary$permissive_entries,
  `Total entries` = region_summary$total_entries,
  `Restrictive share` = sprintf("%.1f%%", 100 * region_summary$restrictive_proportion),
  `States represented` = vapply(region_summary$Region, function(r) length(unique(d$State[d$Region == r])), integer(1)),
  check.names = FALSE
)
show_tbl(region_table, digits = 0)
```

| Region | Restrictive entries | Permissive entries | Total entries | Restrictive share | States represented |
|----|----|----|----|----|----|
| Northeast | 114 | 12 | 126 | 90.5% | 9 |
| Midwest | 64 | 53 | 117 | 54.7% | 12 |
| South | 82 | 62 | 144 | 56.9% | 16 |
| West | 134 | 29 | 163 | 82.2% | 13 |

Table 5: Eligible entries and restrictive shares by region.

The largest entry-weighted restrictive share was in the Northeast
(90.5%); the smallest was in the Midwest (54.7%). The observed regional
difference can reflect the selected classes and number of entries in
this teaching file. The four-region table has Cramér’s V = 0.338; the
ordinary Pearson statistic is chi-square(3) = 62.79, p = 1.49e-13.
Because entry independence is not assured, that p-value is not treated
as confirmatory evidence.

Code

``` r
region_plot
```

![](rand-analysis_files/figure-html/fig-rand-region-1.png)

Figure 1: Entry-weighted restrictive and permissive composition of
eligible legislative entries by region. Segment labels show
within-region percentages; labels above bars show entry totals.

### 5.2 Temporal Variation

Code

``` r
region_period_table <- data.frame(
  Region = as.character(region_period$Region),
  Period = as.character(region_period$Period),
  `Restrictive, n` = region_period$restrictive_entries,
  `Permissive, n` = region_period$permissive_entries,
  `Total, n` = region_period$total_entries,
  `Restrictive share` = ifelse(region_period$total_entries > 0,
    paste0(sprintf("%.1f%%", 100 * region_period$restrictive_proportion),
           ifelse(region_period$total_entries < 20, "*", "")), "No records"),
  check.names = FALSE
)
show_tbl(region_period_table, digits = 0)
```

| Region    | Period    | Restrictive, n | Permissive, n | Total, n | Restrictive share |
|-----------|-----------|----------------|---------------|----------|-------------------|
| Northeast | 2000–2004 | 24             | 1             | 25       | 96.0%             |
| Midwest   | 2000–2004 | 13             | 4             | 17       | 76.5%\*           |
| South     | 2000–2004 | 15             | 4             | 19       | 78.9%\*           |
| West      | 2000–2004 | 17             | 6             | 23       | 73.9%             |
| Northeast | 2005–2009 | 14             | 0             | 14       | 100.0%\*          |
| Midwest   | 2005–2009 | 8              | 22            | 30       | 26.7%             |
| South     | 2005–2009 | 6              | 13            | 19       | 31.6%\*           |
| West      | 2005–2009 | 8              | 5             | 13       | 61.5%\*           |
| Northeast | 2010–2014 | 23             | 4             | 27       | 85.2%             |
| Midwest   | 2010–2014 | 18             | 8             | 26       | 69.2%             |
| South     | 2010–2014 | 18             | 13            | 31       | 58.1%             |
| West      | 2010–2014 | 34             | 5             | 39       | 87.2%             |
| Northeast | 2015–2019 | 28             | 3             | 31       | 90.3%             |
| Midwest   | 2015–2019 | 10             | 9             | 19       | 52.6%\*           |
| South     | 2015–2019 | 28             | 16            | 44       | 63.6%             |
| West      | 2015–2019 | 36             | 7             | 43       | 83.7%             |
| Northeast | 2020–2024 | 25             | 4             | 29       | 86.2%             |
| Midwest   | 2020–2024 | 15             | 10            | 25       | 60.0%             |
| South     | 2020–2024 | 15             | 16            | 31       | 48.4%             |
| West      | 2020–2024 | 39             | 6             | 45       | 86.7%             |

Table 6: Restrictive and permissive entries by region and five-year
period. Asterisks mark cells with fewer than 20 records.

All 20 region-by-period cells contain records. 6 cells have fewer than
20 entries and are marked with an asterisk. Restrictive-entry shares
fell between 2000–04 and 2005–09 in the Midwest (76.5% to 26.7%) and
South (78.9% to 31.6%). Northeast shares stayed high, ranging from 85.2%
to 100.0%; West shares remained above 80% throughout 2010–24. The
pattern is not a uniform monotonic trend across regions. The annual
record count peaked in 2013 with 54 entries; 1 year-by-effect
combination(s) had no entries (Permissive 2002) and are represented as
zero in the annual plot. Counts reflect the selected file rather than
all state legislative activity.

Code

``` r
annual_plot
```

![](rand-analysis_files/figure-html/fig-rand-annual-1.png)

Figure 2: Annual counts of eligible legislative-entry records by
RAND-coded effect direction. Counts represent entries in the selected
dataset.

Code

``` r
interactive_heat
```

Figure 3: Interactive heatmap of restrictive-entry percentages by region
and period. Labels show the percentage and entry count; hover for both
effect counts and the denominator. Gray denotes no records, and an
asterisk marks N \< 20.

[View the static heatmap fallback used on the project
homepage](https://raw.githubusercontent.com/waterrrrrrrr/finalproject/project-cleanup-dec14/docs/images/homepage-rand-heatmap.png).

### 5.3 Law Class Composition

Most records are restrictive-coded, but that overall composition is not
uniform across law classes. In particular, some classes have only
restrictive or only permissive records; those cells contribute to the
separation described above and make the M4 coefficient estimates less
stable. The table and plot display class-specific denominators so that
small categories remain visible.

Code

``` r
class_plot
```

![](rand-analysis_files/figure-html/fig-rand-class-1.png)

Figure 4: Restrictive and permissive entry composition within each law
class; class denominators are reported in
[Table 4](#tbl-rand-law-classes).

### 5.4 Adjusted Regional Associations

The Midwest is the reference in each model. Model 1 compares unadjusted
regional odds; Model 2 adjusts for a linear year trend; Model 3 adjusts
for period; Model 4 additionally adjusts for law class with mean bias
reduction. All four models use the same entries.

Code

``` r
model_table <- data.frame(
  Model = paste0("M", match(model_effects$Model, names(forms))), Region = model_effects$Region,
  `Eligible entries` = model_effects$N,
  `Log OR` = sprintf("%.3f", model_effects$log_odds),
  `SE` = sprintf("%.3f", model_effects$standard_error),
  `Odds ratio (95% CI)` = sprintf("%.2f [%.2f, %.2f]", model_effects$odds_ratio, model_effects$or_ci_low, model_effects$or_ci_high),
  `P-value` = fmt_p(model_effects$p_value),
  check.names = FALSE
)
show_tbl(model_table, digits = 3, align = c("l", "l", "r", "r", "r", "l", "r"))
```

| Model | Region    | Eligible entries | Log OR |    SE | Odds ratio (95% CI)  |  P-value |
|:------|:----------|-----------------:|-------:|------:|:---------------------|---------:|
| M1    | Northeast |              550 |  2.063 | 0.537 | 7.87 \[2.67, 23.14\] | 3.51e-04 |
| M1    | South     |              550 |  0.091 | 0.528 | 1.10 \[0.38, 3.16\]  |    0.864 |
| M1    | West      |              550 |  1.342 | 0.558 | 3.83 \[1.25, 11.74\] |    0.020 |
| M2    | Northeast |              550 |  2.059 | 0.536 | 7.84 \[2.67, 22.99\] | 3.49e-04 |
| M2    | South     |              550 |  0.082 | 0.525 | 1.09 \[0.38, 3.12\]  |    0.876 |
| M2    | West      |              550 |  1.329 | 0.557 | 3.78 \[1.23, 11.57\] |    0.021 |
| M3    | Northeast |              550 |  1.957 | 0.521 | 7.08 \[2.48, 20.18\] | 4.60e-04 |
| M3    | South     |              550 | -0.036 | 0.503 | 0.96 \[0.35, 2.65\]  |    0.943 |
| M3    | West      |              550 |  1.198 | 0.521 | 3.31 \[1.16, 9.44\]  |    0.026 |
| M4    | Northeast |              550 |  1.588 | 0.626 | 4.89 \[1.44, 16.67\] |    0.011 |
| M4    | South     |              550 | -0.818 | 0.495 | 0.44 \[0.17, 1.16\]  |    0.099 |
| M4    | West      |              550 |  1.195 | 0.600 | 3.30 \[1.02, 10.70\] |    0.046 |

Table 7: Regional logistic regression estimates. M1–M3 use
state-clustered HC1 inference with 49 degrees of freedom; M4 uses
mean-bias-reduced estimates with model-based Wald inference.

In Model 1, Northeast entries had 7.87 times the
restrictive-versus-permissive odds of Midwest entries (95% CI
2.67–23.14). The South estimate was close to the Midwest reference,
whereas West entries had higher estimated odds. From Model 3 to Model 4,
the Northeast odds ratio attenuated from 7.08 to 4.89; the South
estimate shifted from 0.96 to 0.44, showing sensitivity to law-class
adjustment; and the West estimate was nearly unchanged (3.31 to 3.30).
These changes should not be attributed to confounding alone: odds ratios
are non-collapsible, M4 uses a different estimation method, and its
model-based inference is not state-clustered. These remain odds
comparisons for database entries, not population risks or evaluations of
firearm-policy outcomes.

Code

``` r
model_plot
```

![](rand-analysis_files/figure-html/fig-rand-or-1.png)

Figure 5: Regional odds ratios relative to the Midwest across the four
logistic models. The vertical reference line denotes an odds ratio of 1.
Model 4 intervals are model-based Wald intervals and are not
state-clustered.

## 6 Robustness: Weighting and State-level Influence

### 6.1 Entry-weighted versus State-weighted Estimates

Code

``` r
weight_table <- data.frame(
  Region = as.character(weighted$Region),
  `States with entries` = weighted$eligible_states,
  `Entries` = weighted$total_entries,
  `Entry-weighted share` = sprintf("%.1f%%", 100 * weighted$entry_weighted_proportion),
  `Equally state-weighted share` = sprintf("%.1f%%", 100 * weighted$state_weighted_proportion),
  `State minus entry (percentage points)` = sprintf("%.1f", weighted$difference_pp),
  check.names = FALSE
)
show_tbl(weight_table, digits = 1)
```

| Region | States with entries | Entries | Entry-weighted share | Equally state-weighted share | State minus entry (percentage points) |
|----|----|----|----|----|----|
| Northeast | 9 | 126 | 90.5% | 86.7% | -3.7 |
| Midwest | 12 | 117 | 54.7% | 47.7% | -7.0 |
| South | 16 | 144 | 56.9% | 43.8% | -13.2 |
| West | 13 | 163 | 82.2% | 63.9% | -18.3 |

Table 8: Regional restrictive shares under entry weighting and equal
weighting of states with eligible entries.

Equal state weighting reduced the restrictive share most in the West (by
18.3 percentage points) and South (by 13.2 points). This occurs because
entry counts are unevenly distributed across states and state-specific
shares vary. The state-weighted value answers the average of
state-specific record proportions, whereas the entry-weighted value
answers the proportion among all included records.

Code

``` r
weight_plot
```

![](rand-analysis_files/figure-html/fig-rand-weight-1.png)

Figure 6: Entry-weighted and equally state-weighted restrictive shares
by region.

### 6.2 Leave-one-state-out Analysis

Code

``` r
loo_table <- data.frame(
  Region = as.character(loo_summary$Region),
  `Full entry-weighted share` = sprintf("%.1f%%", 100 * weighted$entry_weighted_proportion[match(loo_summary$Region, weighted$Region)]),
  `LOO minimum` = sprintf("%.1f%%", 100 * loo_summary$loo_minimum),
  `LOO maximum` = sprintf("%.1f%%", 100 * loo_summary$loo_maximum),
  `Most influential state` = loo_summary$most_influential_state,
  `Largest absolute change (percentage points)` = sprintf("%.1f", loo_summary$max_absolute_change_pp),
  check.names = FALSE
)
show_tbl(loo_table, digits = 1)
```

| Region | Full entry-weighted share | LOO minimum | LOO maximum | Most influential state | Largest absolute change (percentage points) |
|----|----|----|----|----|----|
| Northeast | 90.5% | 88.3% | 92.4% | New York | 2.2 |
| Midwest | 54.7% | 45.8% | 59.8% | Illinois | 8.9 |
| South | 56.9% | 51.6% | 59.4% | Maryland | 5.4 |
| West | 82.2% | 78.5% | 84.8% | California | 3.7 |

Table 9: Range of regional restrictive shares after omitting each state
one at a time.

The largest observed LOO shift was associated with Illinois in the
Midwest (8.9 percentage points). The reported LOO ranges are sensitivity
ranges, not confidence intervals. The broad regional ordering remained
stable for the Northeast and West. South and Midwest switched ranks
under exclusion of Delaware, Maryland, Missouri, Virginia; this
indicates sensitivity of their close baseline percentages to state
composition. Every state is retained in the reported estimates.

Code

``` r
loo_plot
```

![](rand-analysis_files/figure-html/fig-rand-loo-range-1.png)

Figure 7: Full-sample restrictive shares (points) and
leave-one-state-out minimum-to-maximum ranges (segments); segments are
sensitivity ranges, not confidence intervals.

Code

``` r
loo_influence_plot
```

![](rand-analysis_files/figure-html/fig-rand-loo-influence-1.png)

Figure 8: Change in the regional restrictive share after excluding each
state individually. The plot is a sensitivity diagnostic; no state is
removed from the main analysis.

### 6.3 Stability of Regional Rankings

The entry-weighted baseline order from highest to lowest restrictive
share is Northeast, West, South, Midwest. LOO analysis leaves the
Northeast and West at the top in every one-state exclusion considered,
while the South and Midwest can exchange positions. This comparison
concerns descriptive proportions in a selected record set; it does not
establish a stable policy ranking for all laws or current state law
environments.

## 7 Discussion: Interpretation and Limitations

### 7.1 Principal Findings

The teaching sample shows clear differences in the recorded mix of
restrictive and permissive entries across regions, with the largest
unadjusted contrasts involving the Northeast and West relative to the
Midwest. Adjustment for time and law class changed coefficient
magnitudes but did not reverse those two regional contrasts in this
sample. Weighting each state equally lowered the West and South
percentages, and LOO summaries showed that the South–Midwest ordering is
sensitive to individual states. Together, these results illustrate that
conclusions depend partly on the unit being weighted and on the selected
collection of database entries.

### 7.2 Methodological Implications

The analysis treats entries as grouped within states for Models 1–3 and
uses a state-clustered covariance estimator because entries from the
same state may share legal and administrative context ([Cameron and
Miller 2015](#ref-cameronmiller2015)). Separation in the
law-class-adjusted model required finite bias-reduced estimates rather
than ordinary maximum likelihood ([Kosmidis and Firth
2021](#ref-kosmidisfirth2021)). M4’s model-based uncertainty does not
address within-state correlation, so its interval and p-value should be
interpreted more cautiously than those from the clustered models.
Difference between models should not be attributed solely to
confounding: logistic odds ratios are non-collapsible, and covariate
adjustment also changes the conditional estimand.

### 7.3 Study Limitations

The exact RAND release represented by the local `.rda` file has not been
confirmed. The file is a teaching snapshot with selected law classes; an
entry may describe implementation, modification, or repeal and is not
necessarily a unique enacted law. The analysis does not evaluate current
legal status, policy strictness, implementation, or effects on firearm
injury or mortality. Counts are not population denominators. Entries
within a state may be dependent, and regional clustering, temporal
dependence, or spillovers across states are not modeled. The
state-clustered standard errors do not resolve all dependence
structures, and Model 4 remains unclustered. Sparse law classes limit
conventional likelihood-based inference. The findings are descriptive
associations and do not support causal claims or political rankings.

### 7.4 Future Directions

A future update could verify the precise source release and compare the
teaching file with the corresponding RAND download, then examine whether
broader release coverage or alternate entry definitions alter these
descriptive patterns. Such work would require a separately specified
design and validated data provenance. It is outside the scope of this
report.

## 8 Conclusion: Key Findings and Takeaways

Among the 550 eligible records in this RAND-derived teaching dataset,
71.6% were coded restrictive. The restrictive share varied by region and
time: Midwest and South proportions declined in 2005–09, Northeast
proportions stayed high, and West proportions exceeded 80% in every
period from 2010 through 2024, without a uniform monotonic trend.
Northeast and West associations relative to the Midwest remained
positive across adjusted models, while South–Midwest ordering was more
sensitive to state composition and weighting. These results describe
selected legislative entries during 2000–2024; they do not measure all
laws, current policy environments, or policy effects.

## AI Use Disclosure

ChatGPT and OpenAI Codex were used during project planning, discussion
of methods, data-audit interpretation, R implementation and debugging,
test execution, visualization, and report drafting and integration.
Representative requests included “explain the existing clustered and
separation-aware models without adding models,” “fix the empty regional
stacked bar chart,” “verify that all interactive heatmap color values
match the underlying proportions,” and “check the figures, tables,
citations, and rendered website.” The final targeted review also used
Codex to fix these visual defects and validate the reports and site.
This disclosure describes AI assistance; the student remains responsible
for confirming understanding, accuracy, and course-policy compliance. No
Claude Code use is recorded in the project materials reviewed for this
report.

## References

Cameron, A. Colin, and Douglas L. Miller. 2015. “A Practitioner’s Guide
to Cluster-Robust Inference.” *Journal of Human Resources* 50 (2):
317–72. <https://doi.org/10.3368/jhr.50.2.317>.

Hoch, Emily, Amy Nabel, Gregory Weider Fauerbach, Andrew R. Morral,
Terry L. Schell, and Sierra Smucker. 2026. *Development of the RAND
State Firearm Law Database and Supporting Materials*. TL-A243-2-v4. RAND
Corporation. <https://doi.org/10.7249/TLA243-2-v4>.

Kenter, Robert C., Martin K. Mayer, and John C. Morris. 2022.
“Explaining State Differences in Firearm Legislation: A South/Non-South
Analysis.” *Social Science Quarterly* 103 (6): 1371–80.
<https://doi.org/10.1111/ssqu.13193>.

Kosmidis, Ioannis, and David Firth. 2021. “Jeffreys-Prior Penalty,
Finiteness and Shrinkage in Binomial-Response Generalized Linear
Models.” *Biometrika* 108 (1): 71–82.
<https://doi.org/10.1093/biomet/asaa052>.

Siegel, Michael, Molly Pahn, Ziming Xuan, et al. 2017. “Firearm-Related
Laws in All 50 US States, 1991–2016.” *American Journal of Public
Health* 107 (7): 1122–29. <https://doi.org/10.2105/AJPH.2017.303701>.
