
<!-- README.md is generated from README.Rmd. Please edit that file -->

# repracticeExamples

<!-- badges: start -->

<!-- badges: end -->

The goal of `repracticeExamples` is to illustrate use cases and provide
templates for using the `repractice` package at
<https://github.com/mdkarcher/repractice>.

## Installation

You can install the development version of `repractice` like so:

``` r
devtools::install_github("mdkarcher/repractice")
```

## Dependencies

The examples depend on the following packages:

``` r
library(tibble)
library(dplyr)
library(magrittr)
library(glue)
library(repractice)
```

## Files

The `README.Rmd` and `README.md` files contain the source RMarkdown and
rendered Markdown files for this README document.

The `unit_*.R` files contain example practice problems from an example
introductory statistics course divided into four instructional units.

The `rmd_examples.Rmd` file contains an example summative exam drawing
questions from the four units.

The `rmd_examples_clean.pdf` and `rmd_examples_sols.pdf` files contain
pre-rendered PDFs of the exam, without and with solutions visible,
respectively. Note that the source file `rmd_examples.Rmd` uses an
RMarkdown parameter `show_ans` to control whether solutions are shown.
