## Test environments
* Local Windows 11 (Build 23H2), R 4.5.2
* win-builder (devel and release)

## R CMD check results
0 errors | 0 warnings | 0 notes

## Update
This is an update to an existing package, that fixes a dependency / function call warning created by changes made to another package this package depends on (`lme4`).

1. Fixes
 - Updated the `findbars`, `nobars`, etc. functions to be loaded from the `reformulas` instead of the `lme4` package.
 - `PowRPriori` now lists the `reformulas` package in its imports
   
## Reverse dependencies
There are currently no reverse dependencies for this package.
