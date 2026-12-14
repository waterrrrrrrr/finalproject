# finalproject

## Two studies in public health data science

This BST260 project investigates two public health questions using the educational NHANES dataset and the RAND State Firearm Law Database. The first study examines whether physical activity participation and weekly activity frequency are associated with pulse rate among adults aged 19–40. The second explores how the direction of recorded firearm legislative changes varies across U.S. regions and over time (2000–2024).

The project uses R and a reproducible pkgdown website. Both studies are observational and descriptive; the analyses are not intended to establish causal effects. This page currently describes the research plan; quantitative findings and figures will be added once the analyses have been run and reviewed.

## Explore the project

- [Research proposal](https://waterrrrrrrr.github.io/finalproject/articles/proposal.html): research questions, data definitions, planned methods, and limitations.
- [NHANES dataset documentation](https://cran.r-project.org/web/packages/NHANES/refman/NHANES.html).
- [RAND database documentation](https://doi.org/10.7249/TLA243-2-v4).
- [Exercise and resting heart rate: systematic review](https://doi.org/10.3390/jcm7120503).

## Reproducibility

From the repository root, use `devtools::check()` and `pkgdown::build_site()` to check the package and rebuild the site. The exploratory data audit in `inst/scripts/data-audit.R` checks the inputs before analysis. The original proposal documents AI assistance; the December 14 infrastructure update also used ChatGPT.
