# Klimaatlas Visualisation and Comparison Tool

The Klimaatlas Comparometer is a handy tool for comparing two different data versions produced by Klimaatlas. It comes as both a Shiny interface, allowing interactive exploration of the different versions, and a script to quickly generate a large collection of diagnostics.

## Getting started

The versions to compare are specified in `.\config.r`. Generally, this takes the form of a list of possible configurations (`allPaths`) from which two versions are selected for use (`paths`). The following scripts can then be employed

* `src\Generate_comparisons.r` loads all of the files in the configuration and compares them. A PDF of difference maps between the two versions is generated, as well as aset of statistics for the average difference between them e.g. root-mean-square-difference, RMSD. These statistcs are specified in `src\Functions.R`. As a last step, the script renders the notebook `src\Visualise_statistics.Rmd`, presenting the statistics in a more user friendly way. Ouputs are saved in `.\outputs\`
* `src\Shinyappy.R`is a Shiny app that allows you to interactively explore the difference versions. Unlike the other two scripts, the user can choose between multiple versions on the fly.




