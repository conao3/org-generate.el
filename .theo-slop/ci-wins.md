# CI execution time

One conditional saving applies to .github/workflows/test.yml. Group pull
request runs by workflow and PR number and cancel superseded runs. Give
master pushes a unique run ID and keep cancellation disabled for them.

If a new revision supersedes a run just before all three test commands
start, skipping three median local Cort runs avoids an estimated 15.818
runner-seconds (3 x 5.272535717 s). One skipped command saves about
5.273 runner-seconds on that basis. An isolated run saves 0 s. These
estimates exclude queue time, setup, compilation and cancellation latency.
The local Emacs uses source startup. Hosted timings and overlap frequency
are unknown. Parallel jobs do not add their durations to elapsed time.

The three jobs cover distinct Emacs versions. Each calls make test once,
with one build prerequisite. No explicit source tool compilation, Nix,
Cargo, forced single job or duplicate build appears in the workflow.
No explicit dependency cache or job timeout is configured. Measure Keg
setup and dependency resolution before choosing a cache key. A timeout
would bound stalled jobs with no savings on healthy runs. No workflow or
action lock changes are required for this report.
