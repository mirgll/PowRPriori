## Test environments
* Local Windows 11 (Build 23H2), R 4.5.2
* win-builder (devel and release)

## R CMD check results
0 errors | 0 warnings | 0 notes

## Update
This is an update to an existing package, in which `plot_sim_model` was extended to support ICC-based random effects, the `summary` output was reformatted for better readability, and several bugs were fixed.

1. Function changes and improvements:
  - Added `icc_specs` and `overall_variance` parameters (with input validation) to `plot_sim_model` so simulated data can be plotted when random effects are defined via ICCs for Gaussian random-intercept models.
  - Reformatted `summary.PowRPriori` output into a cleaner long-format power table with formatted 95% confidence intervals and a separate `Model Issue Counts` diagnostic table, and fixed a missing newline after the `Family` header.
2. Bug fixes:
  - Fixed a bug in `plot_sim_model.formula` where predictor centering was not applied and a duplicate `center == "auto"` block prevented the interaction-effect centering check from running; also corrected the error message to reference `plot_sim_model()` instead of `power_sim()`.
  - Updated `NAMESPACE` (regenerated with `roxygen2`) so `findbars` and `nobars` are imported from `reformulas` instead of `lme4`.
3. Documentation and vignette:
  - Updated the `plot_sim_model` documentation/examples and the vignette to reflect the new parameters and centering behavior.

## Reverse dependencies
There are currently no reverse dependencies for this package.
