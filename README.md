# Meta-estimates of dead and wounded in the Russia-Ukraine war (2022-)

<!-- ESTIMATES-START -->

## Live estimates

As of **2026-12-15**:
- Estimated deaths: **613,000** to **969,000** (or, roughly **771,000**)
- Estimated casualties: **1,473,000** to **2,259,000** (or, roughly **1,824,000**)

<!-- ESTIMATES-END -->

![Meta-estimate plot](plots/meta-estimate.png)

Our estimate combines public and leaked intelligence on military casualties in the Russia–Ukraine war with geospatial data on conflict intensity derived from our war-fire system and calculations of shifts in areas of control. We fit a generalized additive model (using R’s mgcv package) with three types of predictors:

* Temporal trend: days since 24 February 2022
* Changes in territory: cumulative net changes in area controlled by each side
* War intensity: a tensor-product smooth of cumulative war-fire activity (the sum of daily logged firing events) and cloud cover, both stratified by area of control

From this GAM we derive daily point estimates, 95% confidence intervals and prediction intervals for casualties and fatalities dating back to the start of the invasion. At present we report only Russian losses, as there are too few credible data on Ukrainian fallen to support a robust meta-estimate.

## Limitations
We do not have ground-truth data on Russian (or Ukrainian) losses in Ukraine. Instead, we provide an estimate-of-estimates, which should be interpreted with care. Our model infers what the total dead, and dead and wounded, might be if the underlying estimates are correct—but we cannot guarantee that they are. The precise timing of losses should be treated with special care.

Our models combine estimates from many sources, including two that provide regular figures over time. For Russian casualties, we build a cumulative series from the UK Ministry of Defence’s monthly figures for average daily losses, which come without confidence intervals. For Russian deaths, we sum Meduza and Mediazona’s weekly estimates through 30 August 2026. Both series receive high weight because each contributes many observations to its respective model.

Meduza and Mediazona provide confidence intervals for individual weeks. We cannot derive an interval for the cumulative death toll from those bounds alone because we do not know how errors are correlated across weeks. We therefore fit the model and plot their central estimates. This limitation matters most in the final 35 weeks, when Meduza and Mediazona rely on a different methodology with less precision. Our model gives these more uncertain estimates the same weight as earlier weeks. [Joint study by Meduza and Mediazona](https://meduza.io/en/feature/2026/11/23/more-than-700-000-russian-troops-died-in-the-war-in-ukraine-by-late-september-2026-meduza-and-mediazona-estimate)

**Registered deaths.** Meduza and Mediazona identified registered military deaths in records from a claimed hack of Rosstat, Russia’s federal statistics agency. Each week, we use their cumulative count as a minimum for our estimate and each endpoint of its confidence and prediction intervals. The final count of 488,415 applies from the week ending 30 August 2026 onward.

We also require estimated deaths in each week to be at least the number registered for that week of death. We subtract cumulative registered deaths from our cumulative estimate at each Sunday close, use isotonic regression to make the difference non-decreasing and add the registered deaths back. This keeps the latest total fixed, including in a partial week. It imposes no penalty on sharp changes in weekly deaths. Within each adjusted week we preserve the original daily shares, splitting the total evenly if the original week had no increase.

This adjustment applies only to deaths. We retain the original cumulative confidence and prediction intervals, extending a bound only where needed to include the adjusted estimate. These bands do not measure uncertainty in weekly deaths.

We use the Dutch military intelligence service (MIVD) figure of 500,000 Russian military deaths by 31 December 2025 as a point estimate. It is unclear whether MIVD intended the figure as a central estimate or a lower bound. [MIVD’s 2025 annual report, p. 8](https://www.rijksoverheid.nl/documenten/2026/04/22/openbaarjaarverslagmivd2025)

## Acknowledgements
We would like to thank [Meduza](https://meduza.io/en) and [Mediazona](https://en.zona.media/) for sharing the results of their November 2026 study, and previous studies.

## Prerequisites
- **R** ≥ 4.2
- R packages: `tidyverse`, `lubridate`, `mgcv`, `scales`, `zoo`, `arrow`

The December 2026 exports were fitted with `mgcv` 1.8-42.

## Data Layout
```

scripts/
└─ meta-estimate.R

source-data/deaths-and-casualties-data/
├─ Soldier\_deaths\_casualties\_estimates.csv
├─ UK\_MoD\_monthly\_estimates.csv
├─ meduza\_2024.csv
├─ meduza\_2025\_weekly.csv
├─ meduza\_2026\_weekly.csv
├─ Meduza-dec-2026.parquet
├─ meduza\_2026\_schema.txt
├─ strikes\_by\_location\_and\_day.csv
└─ area\_assessed\_as\_controlled.csv

output-data/tracker/
├─ meta-estimate-casualties.csv
└─ meta-estimate-deaths.csv

plots/
└─ meta-estimate.png

````

## Usage
```bash
Rscript scripts/meta-estimate.R
````

* Halts if the latest observations in both the UK MoD series and the main estimates table are more than 150 days old
* Generates CSVs in `output-data/tracker/` and plot in `plots/`

## Workflow

1. **Load & clean** multiple source CSVs
2. **Merge** estimates (deaths vs. casualties)
3. **Load covariates** (fires, cloud cover, territory changes)
4. **Fit GAM** with splines & tensor terms
5. **Predict** through today, calculate cumulative intervals and apply the weekly registry constraint to deaths
6. **Export** CSVs & save plot

## Outputs

* `output-data/tracker/meta-estimate-casualties.csv`
* `output-data/tracker/meta-estimate-deaths.csv`
* `plots/meta-estimate.png`

## Licence
This software is published by [*The Economist*](https://www.economist.com) under the [MIT licence](https://opensource.org/licenses/MIT). The data generated by *The Economist* are available under the [Creative Commons Attribution 4.0 International License](https://creativecommons.org/licenses/by/4.0/).

The data and files that we have generated from open sources are freely available for public use, as long as *The Economist* is cited as a source.

## Suggested citation
The Economist and Solstad, Sondre (corresponding author), 2025. The Economist's meta-estimate of casualties in the Russia-Ukraine war. First published in the article "Russia's summer offensive looks like its deadliest yet", The Economist, July 9th, 2025.
