##==============================================================================
## 01_run_all.R
## Weekly holidays, Eid and the timing of caesarean births in Bangladesh,
## runs the whole project
## Input   MICS 2019 and MICS 2025 Bangladesh wm.sav in input/2019 and input/2025
## Output  analysis data and saved estimates in output/data, tables in output/tables,
##         figures in output/figures and the log in output/logs
##==============================================================================


##-------------------- Setup --------------------

library(haven)      # reading SPSS files
library(dplyr)      # cleaning and collapsing data
library(tidyr)      # reshaping data
library(stringr)    # cleaning text
library(fixest)     # fixed-effects regressions and tables
library(ggplot2)    # graphs
library(knitr)      # LaTeX tables
library(ragg)       # saving PNG graphs

rm(list = ls())
setFixest_estimation(fixef.rm = "singleton")

## setting project folders
root    <- "C:/Users/abrar/Documents/projects/github-repos/caesarean-birth-timing"
code    <- file.path(root, "code", "r")
input   <- file.path(root, "input")
data    <- file.path(root, "output", "data")
tables  <- file.path(root, "output", "tables")
figures <- file.path(root, "output", "figures")
logs    <- file.path(root, "output", "logs")

## starting the log
sink(file.path(logs, "caesarean_birth_timing_r.log"), split = TRUE)

## setting the graph scheme
theme_set(theme_classic())


##-------------------- Running the project --------------------

source(file.path(code, "02_main.R"), echo = TRUE, max.deparse.length = Inf)
source(file.path(code, "03_tables_figures.R"), echo = TRUE, max.deparse.length = Inf)

sink()
