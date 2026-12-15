# Proposal: Physical Activity, Pulse Rate, and Regional Patterns of Firearm Legislation

**To: BST260 Teaching Team, Fall 2026**

For my final project, I plan to explore two datasets introduced in
class: NHANES and the RAND State Firearm Law Database. The first study
focuses on physical activity and pulse rate in young adults, while the
second examines geographic and temporal differences in firearm
legislation. I will present the two analyses as separate vignettes on my
project website.

## Study 1: Physical Activity and Pulse Rate in Young Adults

### Research Question

**How are participation in physical activity and weekly activity
frequency associated with pulse rate among adults aged 19–40?**

Previous research suggests that regular exercise can lower resting heart
rate ([Reimers et al. 2018](#ref-reimers2018)). I am interested in
whether a similar pattern can be observed among young adults in NHANES
and whether more frequent activity is associated with a lower pulse
rate.

### Data and Variables

I will use the educational `NHANES` dataset from the R package of the
same name, based on the 2009–2010 and 2011–2012 surveys conducted by the
National Center for Health Statistics (NCHS). The package dataset was
resampled from `NHANESraw` for teaching. The **unit of analysis** is a
participant record, and the study population is adults aged 19–40,
inclusive, represented in the dataset.

| Role | Variable | Definition and coding |
|----|----|----|
| Exposure | `PhysActive` | Participation in moderate- or vigorous-intensity sports, fitness, or recreational activities (Yes/No). |
| Exposure | `PhysActiveDays` | Number of active days per week (integer; analyzed among active participants with valid responses). |
| Outcome | `Pulse` | Pulse rate measured over 60 seconds, in beats per minute (continuous). |
| Covariates | `Age`, `Sex`, `Race1` | Age in years, sex, and reported racial/ethnic group. |

I will report missing values and use complete records for each analysis.
Participants reporting no physical activity will remain in the
participation analysis, but the frequency analysis will include only
active participants with valid activity-day responses. I will inspect
activity-day values for inactive participants separately; missing
responses will not be treated as zero.

### Planned Analysis

I will compare the distribution of pulse rate between active and
inactive participants using descriptive statistics and boxplots. Among
active participants, I will plot pulse rate against weekly activity
frequency and examine the association using linear regression.

I plan to adjust for age, sex, and race/ethnicity because these
characteristics may be associated with both activity habits and pulse
rate through physiological and social factors. I will also consider
whether the association differs by sex. An additional model including
BMI will be used as a sensitivity analysis, since BMI may partly reflect
the effects of physical activity.

Physical activity is self-reported, and the data are cross-sectional, so
the associations cannot establish causality. In addition, the teaching
version of NHANES was resampled from the original survey and may contain
repeated participant IDs. I will check for these and interpret
statistical uncertainty cautiously.

## Study 2: Regional and Temporal Patterns of Firearm Legislation in the United States

### Research Question

**How does the proportion of restrictive versus permissive firearm
legislative changes vary across U.S. regions and over time?**

Rather than counting how many laws each state has changed, I want to
examine the direction of those changes and whether regional patterns
have shifted over time.

### Data and Variables

I will use the `gunleg` dataset included in the course project package,
derived from RAND’s State Firearm Law Database ([Hoch et al.
2026](#ref-hoch2026)). The **unit of analysis** is a recorded law entry,
including implementations, modifications, and repeals. The study
population consists of entries for the 50 U.S. states with effective
years 2000–2024; I will exclude 2025 because RAND’s current
documentation describes coverage only through September 1 of that year.

| Role | Variable | Definition and coding |
|----|----|----|
| Exposure | `Region` (derived from `State`) | Northeast, Midwest, South, or West; R’s `state.region` label `North Central` will be recoded as Midwest. |
| Exposure / time | `Effective.Date.Year` | Year the entry took effect; grouped into five-year periods for visualization. |
| Outcome | `Effect` | RAND-coded restrictive or permissive effect relative to the prior legal regime (binary categorical). |
| Covariate | `Law.Class` | Category of firearm law (categorical). |

I will match each state to its region and exclude the District of
Columbia, entries outside 2000–2024, and any records with missing or
unclassifiable states, years, or effects from the main comparison. I
will report the number excluded. The supplied data have no missing
values in these core fields.

### Planned Analysis

I will calculate the number and proportion of restrictive and permissive
entries by region, using the total number of eligible entries in each
group as the denominator. Stacked bar charts and a heatmap will show
regional differences and changes across five-year periods. I will write
a reusable function to summarize these proportions by region and period.

I plan to account for effective year and law class in a simple logistic
regression because the mix of policy categories and the timing of
legislative activity may differ across regions. Since a state can
contribute multiple records, I will also compare state-level proportions
as a sensitivity analysis and interpret model estimates descriptively
rather than rely on independent-entry p-values.

These results will describe the direction of entries in RAND’s selected
law classes, not all legislative activity or the overall strictness of
current laws. The study will not estimate the effect of legislation on
firearm mortality. A comparison with mortality data could be a later
extension if recommended by the teaching team.

## Data Documentation

- National Center for Health Statistics. [National Health and Nutrition
  Examination Survey
  (NHANES)](https://www.cdc.gov/nchs/nhanes/index.html).
- [NHANES R package
  documentation](https://cran.r-project.org/web/packages/NHANES/refman/NHANES.html).
- RAND Corporation. [Development of the RAND State Firearm Law Database
  and Supporting
  Materials](https://www.rand.org/pubs/tools/TLA243-2-v4.html).

## Post-Proposal Update (December 14, 2026)

This dated update records decisions made after the original proposal; it
does not revise the November 18, 2026 prospective plan. The NHANES
participation analysis uses unique participants following an audit of
repeated IDs. The primary activity-frequency analysis is limited to
2009–2010 because activity-day values differed substantially between the
two teaching datasets in 2011–2012; this comparison does not establish
which dataset contains the correct values. In the RAND analysis,
ordinary maximum-likelihood estimation with law-class adjustment
encountered formal separation. The final analysis therefore uses mean
bias reduction for that model and labels its model-based uncertainty
separately from the state-clustered inference used in the other models.

## References

Hoch, Emily, Amy Nabel, Gregory Weider Fauerbach, Andrew R. Morral,
Terry L. Schell, and Sierra Smucker. 2026. *Development of the RAND
State Firearm Law Database and Supporting Materials*. TL-A243-2-v4. RAND
Corporation. <https://doi.org/10.7249/TLA243-2-v4>.

Reimers, Anne Kerstin, Guido Knapp, and Carl-Detlev Reimers. 2018.
“Effects of Exercise on the Resting Heart Rate: A Systematic Review and
Meta-Analysis of Interventional Studies.” *Journal of Clinical Medicine*
7 (12): 503. <https://doi.org/10.3390/jcm7120503>.

## AI Use Disclosure

- Scope of use: I selected the two research topics based on my personal
  interests and made the final decisions about the research questions
  and project scope. I consulted ChatGPT to discuss the feasibility of
  potential topics, clarify dataset characteristics, and organize my
  research ideas into a structured proposal. I also used it to improve
  grammar, readability, and Quarto formatting.
- Prompts:

1.  “Explain the available datasets, their structures, and potential
    research questions.”
2.  “I am interested in the relationship between physical activity and
    resting heart rate in young adults. Is this a feasible research
    topic?”
3.  “How can I study regional differences in firearm legislative changes
    using regional grouping, heatmaps, and chi-square tests?”
4.  “Help me refine the wording, improve clarity and grammar, and adjust
    the Markdown formatting of the proposal for my two selected research
    topics, following the course instructions.”

**December 14 update:** ChatGPT and OpenAI Codex assisted with checking
the repository against course requirements, preserving the original
proposal, adding the post-proposal methods note, and reviewing
scientific and rendering consistency. Representative requests included
“check the project against the course requirements,” “keep the original
November proposal unchanged and label later analysis decisions as a
dated update,” and “correct the report and figure presentation without
changing the approved analyses.” The original research questions and
prospective plan are retained. The student remains responsible for
confirming understanding, accuracy, and course-policy compliance.
