---
title: 'ggswim: Layered swimmer plots for longitudinal research in R'
tags:
  - R
  - ggplot2
  - data visualization
  - swimmer plots
  - longitudinal data
  - clinical research
# TODO: Confirm corresponding author.
authors:
  - name: Richard Hanna
    orcid: 0009-0005-6496-8154
    equal-contrib: false
    affiliation: "1"
  - name: Ezra Porter
    orcid: 0000-0002-4690-8343
    equal-contrib: false
    affiliation: "1"
  - name: Stephan Kadauke
    orcid: 0000-0003-2996-8034
    equal-contrib: false
    affiliation: "2, 3, 4, 5"
affiliations:
  - name: Department of Pathology and Laboratory Medicine, Children's Hospital of Philadelphia, Philadelphia, Pennsylvania
    index: 1
  - name: Department of Biomedical and Health Informatics, Children's Hospital of Philadelphia, Philadelphia, Pennsylvania
    index: 2
  - name: Department of Pathology and Laboratory Medicine, Perelman School of Medicine at the University of Pennsylvania, Philadelphia, Pennsylvania
    index: 3
  - name: Division of Transfusion Medicine, Children's Hospital of Philadelphia, Pennsylvania
    index: 4
  - name: Division of Pathology Informatics, Children's Hospital of Philadelphia, Pennsylvania
    index: 5
date: 23 December 2026 # Draft date. Update on submission.
bibliography: paper.bib
---

# Summary

Subjects in a clinical study may start treatment, experience key events, and
complete or discontinue participation at different times. A swimmer plot shows
each subject's timeline as a horizontal lane on a shared time axis. Lane
segments represent time intervals and can be colored to show disease status.
Markers identify individual events, and arrows can indicate ongoing treatment
or follow-up. Reading across a lane shows how long each interval lasted and
when events occurred. Comparing lanes shows how an individual subject's
clinical course fits into the trial as a whole.
This study-wide view can help reviewers unearth patterns that are difficult
to see in any one timeline, such as events clustering after treatment or
recurring sequences of clinical events.

Developed as an extension of `ggplot2` [@wickham2016], `ggswim` is an open-source
R package for creating swimmer plots. It provides layers for lanes, event
markers, and continuation arrows. Researchers can combine data on time intervals,
discrete events, and study end statuses in a single plot, then customize it
using familiar `ggplot2` tools. The same approach works for any use case that
tracks identifiable units over time.

# Statement of need

Clinical researchers and biostatisticians use swimmer plots to describe
individual clinical courses alongside cohort-level summaries.
For example, a study of CD19 CAR T-cell reinfusion in children with acute
lymphoblastic leukemia used swimmer plots to show remission intervals and the
timing of reinfusions, relapse, and death [@myers2024, Figure 2]. Readers can
compare the timing and sequence of these events across subjects.

A subject's clinical course can span several time intervals with different
disease statuses and include discrete events. Follow-up may have ended or
still be ongoing at the reporting cutoff. Analysts need to display these
details on a shared time axis, with a legend that distinguishes intervals,
events, and ongoing follow-up.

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

The `swimmer_plot()` constructor in `swimplot` creates a new `ggplot2` plot
with base lanes defined by a data frame and column names. `swimplot` also
provides add-on layers for points, lines, text, and arrows. Analysts can add
these layers to the constructor's output or to another `ggplot2` plot with
compatible axis mappings. The package vignette shows how to use scale breaks
and guide overrides to separate legend entries when layers share an
aesthetic [@weiss2021].

The `ggswimmer()` constructor in `ggextreme` creates a new interactive
chart from subject-level data and optional event data. Users can explore
individual records by hovering or clicking. Analysts can customize the
static plot returned by `graph_plot()` with `ggplot2` layers [@sofimahmudi2026].

`ggswim` provides lane, marker, and arrow geoms as independent `ggplot2`
layers. Analysts can add each geom directly to an existing `ggplot2` plot
with compatible time and subject axes. The lane geom lets analysts map
interval start and end times and subject identifiers directly with `aes()`.
The lane and arrow geoms build on `geom_segment()`, and the marker geom
builds on `geom_text()`.

When two layers map color through the same aesthetic, `ggplot2` uses a shared
color scale and guide by default.
In `ggswim`, lanes use the standard color scale and event symbols use a
dedicated marker scale. Lane colors and colored markers can therefore appear
in separate legend groups. A dedicated arrow scale can provide a third group
for continuation arrows.

The four approaches differ in how analysts assemble plots, organize
legends, and produce static or interactive output (\autoref{tab:swimmer-tools}).

| Package     | Swimmer plot constructor | Lane layer with direct `aes()` mappings | Swimmer-specific event and arrow layers | Dedicated marker and arrow legend scales | Static ggplot object | Interactive widget |
|:------------|:-------------:|:---------------:|:---------------:|:----------------:|:----------:|:------------:|
| `ggplot2`   |               | x               |                 |                  | x          |              |
| `swimplot`  | x             |                 | x               |                  | x          |              |
| `ggextreme` | x             |                 |                 |                  | x          | x            |
| `ggswim`    |               | x               | x               | x                | x          |              |

: Comparative breakdown of the landscape for swimmer plot tools in R.\label{tab:swimmer-tools}

# Software design

The layers share a horizontal time axis and a vertical axis for subject
identifiers. The lane layer draws a segment between the start and end of
each time interval. The marker layer uses event times, and the arrow layer
indicates ongoing activity at the end of a lane. The subject identifier
aligns these elements on the same lane.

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
records with consistent subject identifiers and time units. They can align
timelines to a common milestone, such as initial treatment, and choose
interval and event definitions, lane order, and criteria for continuation to
match their reporting needs.

In \autoref{fig:swimmer}, time is measured from initial treatment. Colored
lane segments show disease status over each time interval, and markers
identify additional treatment or the end of follow-up. Arrows begin at the
last observed time for subjects still in follow-up at the reporting cutoff.
The repository includes the synthetic data and R code used to produce the
figure.

![Swimmer plot for four fictional study subjects. Lane segment colors indicate disease status over each time interval, markers indicate additional treatment or the end of follow-up, and arrows indicate ongoing follow-up at the reporting cutoff.\label{fig:swimmer}](swimmer-plot.png)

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

OpenAI Codex (GPT-6) assisted with drafting and editing the manuscript,
locating and checking references, and writing and running the R script for
the example figure.

<!-- TODO: Disclose any additional AI use. Confirm that the authors reviewed,
edited, and validated all AI-assisted outputs and made the core design decisions. -->

# Acknowledgements


We would like to thank Dan Sjoberg, Teun van den Brand, Gina Reynolds, and the rest of the ggplot2-extenders group for their feedback and support in development.

This package was developed by the [Cell and Gene Therapy Informatics Team](https://www.chop.edu/centers-programs/cell-and-gene-therapy-informatics-team/our-team) of the [Children’s Hospital of Philadelphia](https://www.chop.edu).

# Conflict of interest

The authors declare no financial conflicts of interest.

# References
