# Execution time

One conditional win is to cancel superseded pull request runs. In
[run 51762140125](https://github.com/conao3/indent-lint.el/actions/runs/51762140125)
at the audited SHA, job start to completion took 39 s for 31.1 and 35 s
for snapshot. The jobs API reports 18/14 s for Emacs setup, 5/5 s for
Cask setup and 12/10 s for lint and test. These intervals exclude queue time.

Use workflow concurrency grouped by workflow and PR number, with a unique
run ID fallback and cancellation enabled only for pull requests. If both
jobs are obsolete 10 s into each job, the remaining execution budget is
(39 - 10) + (35 - 10) = 54 runner-seconds before cancellation overhead.
An isolated run saves 0 s. This is a scenario estimate, not measured savings.

The sole workflow, test.yml, has no explicit job timeout. A 15-minute cap
would bound stalls. Both versions cover distinct targets. Make shares
.cask and build prerequisites within each job. There is no explicit
dependency cache. The 12/10 s step includes tests and compilation, so its
full duration cannot be credited to caching. A cache needs version and
dependency isolation, especially for snapshot. No Cargo build, explicit
Nix build, forced single-job option or tool source build appears in the
workflow. All four action tags match actions.lock.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
