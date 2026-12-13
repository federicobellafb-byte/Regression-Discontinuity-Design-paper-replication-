This project consists in the replication of some parts of a paper that uses Regression Discontinuity Design (RDD) to test how majoritarian versus proportional electoral systems affect the equilibrium behavior of elected officials. The replicated paper is authored by Stefano Gagliarducci, Tommaso Nannicini, and Paolo Naticchioni (2011), it provides a micro test using data from the Italian House of Representatives to prove that majoritarian systems produce more targeted redistribution and lower rents than proportional representation.

Repository Contents:

RDD.R: This file has the R code used to replicate parts of the paper. It reconstructs the data manipulation and regression models required to generate Tables 1 through 8, as well as the RDD visualizations in Figure 1, utilizing R libraries such as stargazer, ggplot2, and rdrobust.

projectEconometrics.pdf: This document shows the results with some interpretation. It provides a detailed breakdown of the replicated tables and figures, explaining how the RDD strategy successfully eliminates the selection bias seen in the raw data and formally estimates the causal effect of the electoral system.
