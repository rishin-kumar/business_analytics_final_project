# Prague Café Project – Batch 1 (cappuccino price and location)

Final results in results folder : 

    cafe_report.pdf
    results_defense.pdf
    slides.pdf

To re-run, delete figures and tables folders from presentation and report folder.

Open Final Project.Rproj in IDE, or open any file from analysis folder and run `setwd("path/to/repository")` to set file path to repository root folder

Run from this folder, in order:

    Rscript analysis/01_cleaning.R
    Rscript analysis/02_descriptives.R
    Rscript analysis/03_tests.R

Packages: ggplot2, dplyr, xtable, sandwich, lmtest, car, boot, scales, broom, tidyr, readr.
Benchmark guess set to 90.

