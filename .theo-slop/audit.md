# Stage 1 audit

Full review of .dir-locals.el, dired-posframe.el, dired-posframe-tests.el (19 ERT tests), Keg, Makefile, test.yml and actions.lock against README.org.

Five findings await independent review. No deletions.

## F1 Remote resolution can go undetected

Test blind spot in dired-posframe-tests.el:239-248, dired-posframe.el:363

The file-truename stub signals ert-test-failed inside ignore-errors. The resulting nil satisfies should-not. With TRAMP loaded and only the first previewable-path check forced true, the test still passes. Record the call in the stub and assert outside the handler. Keep the independent link and opt-in checks.

## F2 The directory stub rejects unrelated paths

Test isolation in dired-posframe-tests.el:249-252

The same mutation with cold TRAMP fails on file-directory-p for /home/agent/.cache during TRAMP initialization. Restrict the failure to the remote target and delegate other paths. This is a mutation result, not an observed baseline flake.

## F3 Unknown file modes can trigger two identical searches

Duplicated logic in dired-posframe.el:311-315

If path equals target and the first search misses, the fallback scans the same auto-mode-alist again. Preserve fallback for distinct symlink targets. See 10wh.md for the measured default configuration.

## F4 Manual quit advice only forwards to hide

Redundant wrapper in dired-posframe.el:460-462

keyboard-quit takes no arguments on Emacs 30.1. The wrapper discards arguments and calls dired-posframe--hide. Verify compatibility and advice identity before any consolidation. Tests check removal by symbol.

## F5 Customize mislabels minimum height and border width

Documentation bug in dired-posframe.el:124-140

Both nil choices display non-width. The minimum height and width docstrings also name dired-min-posframe. Use dimension-specific labels and the package name.

## Retained coverage

No entire test is vacuous. No redundant explanatory comments, dead legacy paths or fixed sleeps found. The frame positioning branches depend on Emacs and Posframe capabilities. Both navigation paths matter when the global hook is disabled.

## Verification in Codex Cloud

All 19 tests pass in each of ten runs with no skips or observed flakes.
Median wall time is 22.043 seconds. The temporary Debian extraction
requires explicit data paths. Native compilation subprocesses and
overlapping probes contribute to VM timings.

```bash
export root=/tmp/board26633; export LD_LIBRARY_PATH=$root/usr/lib/x86_64-linux-gnu PATH=$root/usr/bin:$PATH POSFRAME_DIR=$root/posframe; export EMACSDATA=$root/usr/share/emacs/30.1/etc EMACSPATH=$root/usr/libexec/emacs/30.1/x86_64-linux-gnu EMACSLOADPATH=$root/usr/share/emacs/30.1/lisp; export EMACS="emacs --dump-file=$(echo $EMACSPATH/*.pdmp)";
make test
$EMACS -Q --batch -L "$POSFRAME_DIR" -L . -l tramp -l dired-posframe-tests.el --eval "(let ((orig (symbol-function 'dired-posframe--previewable-path-p)) (n 0)) (cl-letf (((symbol-function 'dired-posframe--previewable-path-p) (lambda (p) (or (= (cl-incf n) 1) (funcall orig p))))) (ert-run-tests-batch-and-exit 'dired-posframe-test-remote-preview-is-opt-in)))"
$EMACS -Q --batch -L "$POSFRAME_DIR" -L . -l dired-posframe -l "$root/bench.el"
```

Each command exits 0. The mutation command without `-l tramp` exits 1
on the unrelated cache directory check in F2.
