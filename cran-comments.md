## Resubmission

This is a resubmission. In this version I have:

* Unwrapped the example of `rf_eq_estimate()` from `\donttest{}`; it runs in
  about 0.5 seconds.
* Added a small example for `cv_select_K_ml()` (about 0.2 seconds), so every
  exported function has an automatically tested example.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* local macOS (aarch64), R 4.6.2
* GitHub Actions: macOS, Windows and Ubuntu (R release), Ubuntu (R devel and oldrel-1)
