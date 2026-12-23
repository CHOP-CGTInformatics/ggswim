---
title: 'ggswim: Layered swimmer plots for longitudinal research in R'
tags:
  - R
  - ggplot2
  - data visualization
  - swimmer plots
  - longitudinal data
  - clinical research
# TODO: Confirm author order, ORCIDs, corresponding author, and affiliations.
authors: []
affiliations: []
date: 23 December 2026 # Draft date. Update on submission.
bibliography: paper.bib
---

# Summary

Subjects in a clinical study may start treatment, experience key events, and
complete or discontinue participation at different times. A swimmer plot shows
each subject's timeline as a horizontal lane on a shared time axis. Changes in
the lane's appearance show periods in different states, symbols mark individual
events, and arrows can indicate ongoing treatment or observation. Reading across
a lane shows when events occurred and how long each state lasted. Comparing lanes
shows how an individual subject's course fits into the trial as a whole.
This study-wide view can help reviewers unearth patterns that are difficult
to see in any one timeline, such as events clustering after treatment or
recurring sequences of clinical events.

Developed as an extension of `ggplot2` [@wickham2016], `ggswim` is an open-source
R package for creating swimmer plots. It provides layers for lanes, event
markers, and continuation arrows. Researchers can combine data on intervals,
discrete events, and study end statuses in a single plot, then customize it
using familiar `ggplot2` tools. The same approach works for any use case that
tracks identifiable units over time.

# Statement of need

Clinical researchers and biostatisticians use swimmer plots to examine and
communicate individual clinical trajectories alongside aggregate results.
For example, a study of CD19 CAR T-cell reinfusion in children with acute
lymphoblastic leukemia used swimmer plots to show remission intervals and the
timing of reinfusions, relapse, and death [@myers2024, Figure 2]. Readers can
see when an event occurred in a subject's clinical course and compare that
sequence across subjects.

A subject's clinical record may describe several disease status intervals,
document events at specific times, and indicate whether observation ended or
was ongoing at the reporting cutoff. Analysts need a way to visualize the
subject's clinical course that accounts for all of these elements on a
shared time axis. The legend helps readers interpret the course by
distinguishing which marks describe intervals, which mark events, and which
indicate ongoing activity.

An approachable workflow should let analysts use the `ggplot2` mappings,
themes, and reporting code they already know. Layers named for lanes, events,
and continuation give analysts a starting point, and distinct symbols and
clear labels make events and arrows easier to distinguish without relying on
color alone. With a scripted workflow, analysts can reproducibly generate
figures as enrollments and timelines change.

# State of the field

General-purpose `ggplot2` geometries can draw a swimmer plot with segments,
points or text, and arrowheads. This gives analysts control over the display
and requires them to coordinate the layers' aesthetic mappings and guides.
Analysts can create separate guides by mapping different aesthetics or using
an extension that supports multiple color scales. They can then configure the
legend keys to reflect the marks drawn in each layer [@wickham2016].

`swimplot` provides `swimmer_plot()`, a plot constructor, meaning a function
that creates a new plot object from input data. It takes a data frame and
column names and returns a `ggplot2` plot that accepts standard layers.
Its companion functions return layers for points, lines, text, and arrows
that can also be added to existing plots with compatible axis mappings
[@weiss2021].

`ggextreme` provides `ggswimmer()`, a constructor that creates an interactive
chart from subject-level data and optional event data. Users can explore
individual records by hovering or clicking. To compose with `ggplot2` layers,
`graph_plot()` returns the underlying static plot [@sofimahmudi2026].

`ggswim` was designed around independently composable `ggplot2` layers.
The lane and arrow geoms build on `geom_segment()`, and the marker geom
builds on `geom_text()`. Analysts can add a swimmer layer to an existing plot
or combine it with other `ggplot2` layers. When two layers map color through
the same aesthetic, `ggplot2` uses a shared color scale and guide by default.
In `ggswim`, lanes use the standard color scale and event symbols use a
dedicated marker scale. Lane colors and colored markers can therefore appear
in separate legend groups. A dedicated arrow scale can provide a third group
for continuation arrows.

The four approaches differ in how analysts assemble plots, organize
legends, and produce static or interactive output (\autoref{tab:swimmer-tools}).

| Package     | Swimmer plot constructor | Lane layer with direct `aes()` mappings | Swimmer layers for existing plots | Dedicated marker and arrow legend scales | Static ggplot object | Interactive widget |
|:------------|:-------------:|:---------------:|:---------------:|:----------------:|:----------:|:------------:|
| `ggplot2`   |               | x               |                 |                  | x          |              |
| `swimplot`  | x             |                 | x               |                  | x          |              |
| `ggextreme` | x             |                 |                 |                  | x          | x            |
| `ggswim`    |               | x               | x               | x                | x          |              |

: Comparative breakdown of the landscape for swimmer plot tools in R.\label{tab:swimmer-tools}

# Software design

The geoms share a horizontal time axis and a vertical axis for subject
identifiers. The lane layer uses start and end times, and the marker layer
uses event times. The arrow layer indicates ongoing activity at the end of
a subject's lane. The subject identifier aligns these elements on the same
lane.

The package follows `ggplot2`'s layer model. Geoms can use their own data and
aesthetic mappings or inherit them from the plot. Analysts can use standard
facets, axis scales, and themes to organize and format the result. The marker
and arrow scales simplify legend setup by letting analysts specify categories,
labels, and entry order in one place. Each scale applies the same styling to
the plotted marks and their legend keys. Standard guide controls can also
order the legend groups, such as placing disease status before study events
and ongoing follow-up.

The [Getting Started vignette](https://chop-cgtinformatics.github.io/ggswim/articles/ggswim.html)
illustrates how to prepare data for each layer. Analysts prepare their own
records with consistent subject identifiers and time coordinates. They
choose the time origin, interval and event definitions, lane order, and
criteria for continuation to match their reporting needs.

In \autoref{fig:swimmer}, colored segments show changes in disease status,
two symbols distinguish additional treatment from the end of follow-up, and
arrows identify participants whose follow-up is ongoing. The repository
includes the synthetic data and R code used to produce the figure.

![Swimmer plot for four fictional study participants. Lane colors indicate disease status, symbols mark additional treatment or the end of follow-up, and arrows indicate follow-up ongoing at the reporting cutoff.\label{fig:swimmer}](swimmer-plot.png)

# Research impact statement

`ggswim` was presented at R/Medicine 2025 in a session on constructing swimmer
plots for clinical research [@hanna2025]. A PHUSE APAC Connect 2026 poster on
swimmer plots in clinical programming also identifies it among the R tools
available for layered displays [@kini2026]. The package includes demonstration
datasets that let researchers reproduce the vignette's clinical reporting
example with separate disease assessment, reinfusion, and study outcome
records.

<!-- TODO: Add documented use of ggswim in a study, publication, or research workflow. -->

# Installation

The release version is available from
[CRAN](https://cran.r-project.org/package=ggswim). Install it from R with
`install.packages("ggswim")`. The source code and development version are
available on [GitHub](https://github.com/CHOP-CGTInformatics/ggswim).

# AI usage disclosure

OpenAI Codex (GPT-6) assisted with drafting this manuscript, identifying
references, and writing and checking the R script for the example figure.

<!-- TODO: Confirm any other AI use and document the authors' review, edits,
validation, and ownership of the core design decisions before submission. -->

# Acknowledgements


We would like to thank Dan Sjoberg, Teun van den Brand, Gina Reynolds, and the rest of the ggplot2-extenders group for their feedback and support in development.

This package was developed by the [Cell and Gene Therapy Informatics Team](https://www.chop.edu/centers-programs/cell-and-gene-therapy-informatics-team/our-team) of the [Children’s Hospital of Philadelphia](https://www.chop.edu).

# Conflict of interest

The authors declare no financial conflicts of interest.

# References
