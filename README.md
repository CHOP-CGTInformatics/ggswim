
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggswim <a href="https://chop-cgtinformatics.github.io/ggswim/"><img src="man/figures/logo.png" align="right" height="138" /></a>

<!-- badges: start -->

[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-greeen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![CRAN
status](https://www.r-pkg.org/badges/version/ggswim)](https://CRAN.R-project.org/package=ggswim)
[![Downloads Per
Month](https://cranlogs.r-pkg.org/badges/ggswim)](https://cran.r-project.org/package=ggswim)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/ggswim)](https://cran.r-project.org/package=ggswim)
[![R-CMD-check](https://github.com/CHOP-CGTInformatics/ggswim/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CHOP-CGTInformatics/ggswim/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/CHOP-CGTInformatics/ggswim/branch/main/graph/badge.svg)](https://app.codecov.io/gh/CHOP-CGTInformatics/ggswim?branch=main)
<!-- badges: end -->

**Swimmer plots with ggplot2.**

ggswim extends ggplot2 with lanes, event markers, and continuation
arrows for visualizing timelines. Build and customize your plot with
familiar layers, scales, and themes.

- Show changes over time along each lane.
- Give events their own symbols, colours, and legend.
- Add arrows to indicate ongoing activity or follow-up.

## Example: following patients through a clinical trial

Clinical trials are one application of swimmer plots. This example uses
the package’s demonstration data to show disease assessments,
reinfusions, and study outcomes. Each lane represents a patient; arrows
indicate ongoing follow-up.

<img src="man/figures/README-clinical-example-1.png" alt="Swimmer plot of individual patient timelines. Coloured lane segments show disease assessments, markers identify reinfusions and end-of-study events, and arrows indicate ongoing follow-up." width="100%" />

## Installation

The release version can be installed from
[CRAN](https://cran.r-project.org/package=ggswim).

``` r
install.packages("ggswim")
```

You can install the development version of ggswim from
[GitHub](https://github.com/CHOP-CGTInformatics/ggswim):

``` r
pak::pak("CHOP-CGTInformatics/ggswim")
```

## Make this plot

Prepare the included datasets, then combine lanes, arrows, and markers
in a single ggplot. Each layer can use its own data while sharing the
same axes. Expand the setup block and run it before the plot code; it
creates `all_events` and `arrow_data`, which the plot needs.

<details>
<summary><strong>Click to expand: load packages and prepare the example data</strong></summary>

``` r
library(ggswim)
library(ggplot2)

all_events <- dplyr::bind_rows(infusion_events, end_study_events)

# Add arrows only for patients without an end-of-study event.
arrow_data <- patient_data |>
  dplyr::left_join(
    dplyr::select(end_study_events, pt_id, label),
    by = "pt_id"
  ) |>
  dplyr::select(pt_id, end_time, label) |>
  dplyr::filter(.by = pt_id, end_time == max(end_time)) |>
  dplyr::filter(is.na(label)) |>
  dplyr::distinct()
```

</details>

``` r
ggplot() +
  geom_swim_lane(
    data = patient_data,
    aes(x = start_time, xend = end_time, y = pt_id,
        colour = disease_assessment)
  ) +
  geom_swim_arrow(
    data = arrow_data,
    aes(xend = end_time, y = pt_id),
    arrow_head_length = grid::unit(0.15, "inches")
  ) +
  geom_swim_marker(
    data = all_events,
    aes(x = time_from_initial_infusion, y = pt_id, marker = label),
    size = 4
  ) +
  scale_colour_brewer(name = "Disease assessment", palette = "Set1") +
  scale_marker_discrete(
    # Match styles to event categories in the order given by limits.
    glyphs = c("⬤", "⬤", "⚠️", "❌", "✅"),
    colours = c("#ffde00", "#ed207f", NA, NA, NA),
    limits = c("First Reinfusion", "Second Reinfusion",
               "Other End Study Reason", "Deceased",
               "Completed Study Follow-Up"),
    name = "Study events"
  ) +
  labs(
    title = "Disease assessments and reinfusions over time",
    x = "Time since initial infusion (months)", y = "Patient ID"
  ) +
  theme_ggswim()
```

## Explore more

- [Getting
  started](https://chop-cgtinformatics.github.io/ggswim/articles/ggswim.html):
  build a swimmer plot step by step.
- [Adding
  arrows](https://chop-cgtinformatics.github.io/ggswim/articles/adding_arrows.html):
  control continuation indicators and arrow legends.
- [Gallery](https://chop-cgtinformatics.github.io/ggswim/articles/gallery.html):
  explore custom glyphs, icons, and themes.

## Contributing

[Issues](https://github.com/CHOP-CGTInformatics/ggswim/issues) and [pull
requests](https://github.com/CHOP-CGTInformatics/ggswim/pulls) are
welcome. By participating, you agree to follow our **Code of Conduct**.
