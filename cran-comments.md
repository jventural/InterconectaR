## Submission summary

Update of InterconectaR from 1.1.0 (on CRAN since 2026-12-03) to 1.4.0
(1.2.0 and 1.3.0 were only released on GitHub). The update adds three
functions: plot_item_allocation(), which plots the all.dimensions table of
EGAnet::itemStability() (the share of bootstrap replicates in which each item
falls in each community); stability_summary(), which returns item stability
and structural consistency (EGAnet::itemStability() and
EGAnet::dimensionStability()) as two tables and two plots; and ega_report(),
which drafts the data analysis and results sections of an EGA through the
Anthropic Messages API. No existing function was changed. New imports: httr2
and jsonlite, used only by ega_report(). Its example is in \dontrun because it
needs an API key and an internet connection, and each call is billed to the
user's account; the function never runs on load or in tests.

## Test environments

* Local: Windows 11 x64, R 4.6.1 (R CMD check --as-cran --run-donttest,
  PDF manual built with pdflatex)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Package check page

All flavors of version 1.1.0 are OK on the CRAN check page.

## Reverse dependencies

There are no reverse dependencies on CRAN.
