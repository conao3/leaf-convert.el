# CI execution time

One conditional saving in test.yml. Cancel superseded runs within the same
pull request. Use the workflow name and PR number as the concurrency group,
with a unique run ID for non-PR runs. Enable cancellation only for PRs.

[Master run 51757352568](https://github.com/conao3/leaf-convert.el/actions/runs/51757352568)
at the audited SHA supplies a six-job timing profile. First step start and last step end
timestamps exclude queue time. The following estimate assumes each old job
has executed 20 seconds at cancellation and ignores cancellation overhead.

| Emacs | Job seconds | Remaining runner seconds |
| --- | ---: | ---: |
| 26.1 | 26 | 6 |
| 26.2 | 33 | 13 |
| 26.3 | 34 | 14 |
| 27.1 | 30 | 10 |
| 31.1 | 60 | 40 |
| snapshot | 76 | 56 |
| Total | 259 | 139 |

That scenario saves 139 aggregate runner seconds per superseded matrix.
An isolated run saves zero. Actual overlap frequency is unknown.

The six versions cover distinct runtimes. Only 31.1 runs lint, which
reuses the test target's .cask directory. No explicit dependency cache
spans runs. Test steps take 10 to 55 seconds including dependency setup,
compilation and tests. Cache restore cost and install time are not isolated,
so no cache saving is counted. The workflow has no Cargo build, explicit
Nix build, single-job override or tool compilation step. A job timeout
would bound hangs but saves zero seconds on these successful jobs.
All four action references use release tags and appear in actions.lock.
No workflow change is included.
