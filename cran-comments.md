## Release summary

This is a release to fix the ERRORs shown for the macOS flavors at
https://cran.r-project.org/web/checks/check_results_dispositionEffect.html

* The ERRORs were caused by `difftime_financial()`, which interpreted market
hours in the system time zone rather than in the time zone of the data. They
were reproduced by setting TZ to Pacific/Auckland and America/New_York, as
suggested by the CRAN team, and are now fixed.

* Added a regression test that runs under several time zones.


## Test environments

* local Ubuntu 22.04, R 4.6.2, with TZ=Pacific/Auckland and TZ=America/New_York
* Windows Server 2022 (on github-actions), R 4.6.2
* macOS Tahoe 26.7.3 (on github-actions), R 4.6.2
* Ubuntu 26.04 (on github-actions), R 4.6.2 and R-devel
* Ubuntu 26.04 (on github-actions), R 4.6.2, with TZ=Pacific/Auckland and
TZ=America/New_York


## R CMD check results

There were no ERRORs, WARNINGs or NOTEs on github-actions.

0 errors | 0 warnings | 0 notes
