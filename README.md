# ride_sharing_the_wealth
Replication codes for NATCITIES-25060856B
README

The accompanying script computes the quantitative results reported in “Ride-Sharing the Wealth: Effects of Uber and Lyft on Jobs, Wages and Regional GDP” and requires the following four files implemented in R 4.1.0 or a more recent edition.  Please note that cloud-based platforms like CodeOcean may not contain the necessary dependencies to run this script, and it may need to be downloaded and run locally.

2025-09-14 Nature Cities Script.R

2025-09-14 TNC Dataset Inflation Adjusted.csv

2025-09-14 Median Household Income 2010.csv

2025-09-14 Population Density 2010.csv

The first CSV dataset is needed for all econometric models; the second two are for reproducing scatterplots in the supplementary information (SI).

Each chunk of R code in the script is commented according to its corresponding table in the main paper or SI, with the modified difference-in-differences models on lines 29-301.

For each estimator (both universal and varying base period Callaway and Sant’Anna, Sun and Abraham, stacked regression, and two-way fixed effects), the outcome variable in question must first be selected by running one (and only one) of the five yname variable lines, selecting logEmpPerCapWA, logEmpUPerCapWA, logEarnBegTotalPerCapWA, logEarnUTotalPerCapWA, or logGDPPerCap.

Each estimator computes average treatment effects and produces event study estimates for a window before and after treatment, corresponding to event study figures listed in the comments.

Lines 304-346 produce the data availability histogram in the SI (Figure 8)

Lines 348-363 produce the population density scatterplot in the SI (Figure 9)

Lines 365-379 produce the median household income scatterplot in the SI (Figure 10)

Lines 381-406 produce the beginning and end period (2010 and 2019) summary statistics as reported in the SI (Table 2)

Lines 408-429 produce the before and after launch (varying years) summary statistics from the SI (Table 3)

Lines 431-508 execute a Wald test for parallel trends, in support of the DiD methods used (SI Table 4)

CONTACT

If you have problems, questions, ideas, or suggestions, please reach out to Adam Koling (adam.koling.DPHIL@said.oxford.edu).  
