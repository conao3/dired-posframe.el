# CI execution time

One conditional saving in .github/workflows/test.yml. Group pull request
runs by workflow and PR number and cancel superseded runs. Give master
pushes unique run IDs to preserve every push. With six active matrix jobs
and 30 seconds remaining per job, immediate cancellation saves 180 runner
seconds before cancellation overhead. This is a worked example excluding
queue wait. Savings are zero for isolated runs. No hosted timings are
available from the local suite.

The build job has no timeout-minutes. An explicit limit would bound hangs
but saves zero seconds on successful runs. Set it from hosted durations.
No dependency cache is explicit. Measure Keg downloads before adding a
cache keyed by Emacs version and dependencies. No Nix or Cargo commands,
forced single-job builds or explicit tool compilation appear in the workflow.
The two test conditions are mutually exclusive. Only 31.1 runs lint.
All four uses entries reference release tags matching actions.lock.

Documentation only. WORKFLOW_ACTIONS_LOCK_NEEDED: no
