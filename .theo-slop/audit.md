# Stage 1 review

All 23 ERT tests pass in each of ten runs. No intermittent failures observed. The four findings below require independent review before changes.

## 1. Missing buffer names signal before promise creation

`indent-lint.el:362-371`

Calling (indent-lint "no-such-test-buffer") in fresh batch Emacs signals (wrong-type-argument stringp nil) at with-current-buffer. The startup error handler begins later. Check for a live source inside the promise and test the status 3 path.

## 2. Stale-result test waits an extra 100 ms

`tests/indent-lint-test.el:280-292`

The worker sleeps for 0.1 s and runs to completion. The test already asserts a running check and edits the source before waiting. Verify with a completion barrier or controlled callback that removing the delay still detects a missing tick guard.

## 3. Two helpers repeat promise waiting

`tests/indent-lint-test.el:35-59`

Both helpers attach a callback, impose a 10-second deadline and pump process output until a result arrives. A shared await helper could preserve separate timeout messages and leave report cleanup in --check.

## 4. File eligibility predicate appears twice

`indent-lint.el:433-442`

The public file and private batch paths both require a readable non-directory. Share only the predicate if consolidating. Preserve promise rejection and batch status 3 separately.

## Coverage and exclusions

The scope in audit.json covers both packages, all test and fixture files,
the lint driver and build scripts. No unfailable test, redundant wrapper,
comment restating code or dead legacy path identified. The Flycheck
interrupt adapter accepts a checker argument that cancellation does not.
Process-output waits can return early. The three 30-second child delays
exercise interruption, timeout and buffer cleanup and are excluded.
