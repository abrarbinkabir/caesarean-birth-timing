**==============================================================================
** 01_run_all.do
** Weekly holidays, Eid and the timing of caesarean births in Bangladesh,
** runs the whole project
** Input   MICS 2019 and MICS 2025 Bangladesh wm.sav in input/2019 and input/2025
** Output  analysis data and saved estimates in output/data, tables in output/tables,
**         figures in output/figures and the log in output/logs
**==============================================================================


**-------------------- Setup --------------------

version 17
clear all
capture log close

** setting project folders
global root    "C:/path/to/folder"
global code    "$root/code/stata"
global input   "$root/input"
global data    "$root/output/data"
global tables  "$root/output/tables"
global figures "$root/output/figures"
global logs    "$root/output/logs"

** starting the log
log using "$logs/caesarean_birth_timing.log", replace text

** setting the graph scheme
set scheme s2color


**-------------------- Running the project --------------------

do "$code/02_main.do"
do "$code/03_tables_figures.do"

log close
