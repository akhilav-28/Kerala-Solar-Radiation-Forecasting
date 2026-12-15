@echo off
REM Run this batch file from the project folder.
Rscript -e "shiny::runApp('.', launch.browser=TRUE)"
pause
