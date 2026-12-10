## Submission summary

Update of InterconectaR from 1.1.0 (on CRAN since 2026-12-03) to 1.2.0.
The update adds one function, plot_item_allocation(), which plots the
all.dimensions table of EGAnet::itemStability() (the share of bootstrap
replicates in which each item falls in each community). No existing function
was changed. The new function uses only ggplot2, stats and EGAnet, already in
Imports; no new dependencies.

## Test environments

* Local: Windows 11 x64, R 4.6.1 (R CMD check --as-cran --run-donttest,
  PDF manual built with pdflatex)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Package check page

All flavors of version 1.1.0 are OK on the CRAN check page.

## Reverse dependencies

There are no reverse dependencies on CRAN.
