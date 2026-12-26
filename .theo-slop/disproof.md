# Stage 2 independent review

Reviewed `bd1d130fd4353c72e077cfe71823458168273f64` against the Stage 1 API inventory.

**2 survived, 2 disproved, 0 vetoed** among the four audit findings.

Static review of source, README, ERT, build and workflow plus recalculation of Stage 1 data. Cloud provisioning failed. No fresh ERT, mutation or timing runs.

## 1. Missing buffer names signal before promise creation (survived)

`indent-lint.el:362-371`

README.org accepts a name or object. An absent name makes get-buffer return nil. Optional nil arguments to buffer-name and buffer-chars-modified-tick can refer to the current buffer, but with-current-buffer then tries to select nil before promise-new or its error handler. A caller cannot attach promise-then. Neither indent-lint-file passing a visited buffer nor the live-buffer guard in indent-lint-diagnostics protects direct callers. Existing standalone tests use live buffers. Check a missing name and a killed object for resolution to (3 nil), with no worker, popup or change to the current buffer's latest request. Preserve live name, object and omitted arguments.

## 2. Stale-result test waits an extra 100 ms (survived)

`tests/indent-lint-test.el:280-292`

The 100 ms hook runs to completion. It serves no interruption or timeout. The worker snapshots the bad text before make-process. flycheck-indent--start captures the tick and tests it on delivery. Hold the completion callback at the indent-lint--start boundary until after the edit. Deliver status 1 with '2: warning: Indent mismatch' and a newline. With the guard the adapter sends finished with nil. Without it the parser produces a line 2 warning, as in the adjacent fileless test. Assert delivery once, no warnings and finished, plus a matching-tick control that reports line 2. This ordering removes the mandatory sleep without relying on scheduler speed. Simply deleting the sleep leaves timing implicit.

## 3. Two helpers repeat promise waiting (disproved)

`tests/indent-lint-test.el:35-59`

Both helpers need to pump events until their promises settle. The 50 ms interval is an interruptible upper bound. Diagnostics callers consume a plist including worker and diff errors. Standalone callers need popup suppression, report text and unwind-protect cleanup. The common loop works in both cases, and extracting it fixes no defect or measured bottleneck.

## 4. File eligibility predicate appears twice (disproved)

`indent-lint.el:433-442`

Both checks are live. indent-lint-file rejects with (fail-file-readable filepath) before visiting. The batch path catches the error as status 3, preserves already visited buffers and continues in argument order. The batch JSON and buffer ownership tests depend on these distinctions. Factoring two built-in predicates adds indirection without a correctness or demonstrated performance benefit.

## Protected sleeps and public API

Keep all three 30 second victims in tests/indent-lint-test.el. The fake diff must remain alive for explicit interruption, the batch child must outlast the 0.05 second timeout and the Flycheck worker must survive until buffer death. Stage 1 excluded these from its four findings.

Keep both features, customization groups, all options, commands, promise shapes, checker registration, interrupt signature and batch text, JSON and exit semantics. No symbols removed.

## Additional leads outside the four findings

### 10wh.md

Reject the worker split as proposed. Recomputing the ten paired log ratios gives 1.721278x with a 95% lower endpoint of 1.602423x. Fixed AB order under load and two repeated source fixtures do not establish equivalence. A public indent-lint-before-indent-fn hook can check (featurep 'promise) and fail if the worker drops that require. The hook test checks buffer contents, not dependency availability. Make test also byte-compiles both packages with warnings fatal. No compiled comparison was supplied.

### ci-wins.md

Reject as speculative. test.yml runs make lint test on 31.1 and snapshot. The 54 runner-seconds assume two superseded jobs after 10 seconds. An isolated run saves zero. A timeout bounds stalls and no cache benefit was measured.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
