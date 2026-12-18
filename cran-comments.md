## Test environments

- Local Windows installation, R 4.3.2
- Local Windows installation, R 4.4.1
- Windows Server 2022 x64 (win-builder), R-release 4.6.2
- Windows Server 2022 x64 (win-builder), R-devel (2026-12-17 r91109)

## R CMD check results

Both final win-builder checks completed with:

0 errors | 0 warnings | 0 notes

Local checks completed with:

0 errors | 0 warnings | 1 note

The local NOTE was:

```
checking for future file timestamps ... NOTE
  unable to verify current time
```

This NOTE was not present in either final win-builder check.

## Submission comments

This is an update to DIETCOST, version 1.0.0.1.

This release addresses issues in constraint handling, weekly dietary calculations, Monte Carlo simulation, and the consistency of saved results. Documentation and example datasets have been updated accordingly.

Four regression test scripts have been added to verify the corrected behavior. All regression tests passed on both R-release and R-devel.
## Resubmission

This resubmission addresses the CPU-to-elapsed-time NOTE reported by the Debian incoming checks.

JVM parallelism has been restricted during the saved meal reports regression test. All existing regression assertions have been retained. No package functionality has changed.

Additional validation:

- Local Windows, R 4.3.2: 0 errors, 0 warnings, 1 NOTE (unable to verify current time).
- Ubuntu 26.04.1 LTS, R-devel (2026-12-15 r91103), GitHub Actions: 0 errors, 0 warnings, 0 notes.

The CPU-to-elapsed-time NOTE was absent in two subsequent Linux checks with the timing threshold set to 2.
