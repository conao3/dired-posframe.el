# Independent review of ebf3d0fe3a0d

Four findings survived, one was disproved and none required a sleep veto.
All 19 ERT tests passed in an isolated copy using make test with Emacs
30.1 nox and Posframe 1.5.4 at 1a6a25c. Probes changed bindings in memory.

## F1 Remote resolution can escape detection (survived)

dired-posframe-tests.el:239-248

With TRAMP preloaded, forcing only the first previewable-path check true and logging ert-fail showed 'Remote path was resolved' while ERT passed. At dired-posframe.el:363 ignore-errors turns that signal into nil, satisfying should-not. Record the attempted resolution, return nil from the stub for the remote fixture and assert the flag stayed clear outside the handler. Keep both later checks.

## F2 The link test rejects unrelated directory checks (survived)

dired-posframe-tests.el:249-252

Tried the same mutation in a fresh process without preloading TRAMP. The direct guard bypass delays TRAMP initialization until the link case. The backtrace shows file-directory-p on /home/agent/.cache triggering the remote-target failure. This is a reproducible false attribution under mutation. The unchanged suite passed. Delegate unrelated paths to the original predicate and keep the failure for the exact remote target.

## F3 Skip irrelevant text mode lookup under the default (survived)

dired-posframe.el:311-346

The only caller is --prepare-file. Recognized images return earlier, binary data gets a notice and the text branch discards image-mode. With exactly (image-mode) allowed, bypassing the lookup preserved output and exceeded 1.5x in all ten miss samples. Retain the original lookup for custom lists, including path precedence and fallback to distinct targets. Reject a separate equal-path guard as a general speed claim given the mixed timings below.

## F4 Keep the manual quit advice (disproved)

dired-posframe.el:289-293, 431-462

The wrapper is live. Manual show installs it and hide removes it by symbol. It accepts arbitrary advice arguments while hide takes none. The public advice alist uses a different, mode-conditional quit handler. Even though keyboard-quit takes no arguments here, replacing the wrapper would make existing removal assertions check an unused symbol. No demonstrated bug or measurable benefit justifies changing this lifecycle.

## F5 Correct misleading Customize metadata (survived)

dired-posframe.el:124-140

All three nil choices say non-width. Minimum height is measured in lines and border width in pixels. Both minimum docstrings name dired-min-posframe. README.org:85-87 and the distinct keywords in --display confirm the intended options. Correct the labels and package name only. Preserve values, types and defaults, including numeric zero for a disabled border.

## F3 measurement limits

Used the 10wh.md harness with /tmp/bench27822/sample.xyzzy containing
seven bytes (sample plus LF). Verified no matching auto-mode-alist entry.
Timed 200 full --prepare-preview calls per sample with output checks,
GC before each sample and one warm-up triple excluded. Alternated CBA
and ABC order. The JSON records milliseconds in ABC order.

- A uses the original byte-compiled function.
- B guards the fallback with unequal path and target, byte-compiled.
  Median paired A/B was 1.53x. Five of ten pairs missed 1.5x.
- C uses the exact default-list shortcut from 10wh.md. Median paired
  A/C was 6.17x and the smallest ratio was 3.67x.

A negative control under /tmp/review27822/ matched the case-insensitive
/tmp/Re text rule despite the unknown suffix. B cannot save a second
scan on that hit. With text-mode and emacs-lisp-mode enabled, all three
variants selected emacs-lisp-mode for a miss pointing at target.el and
for link.el pointing at target.txt. These timings exclude frame display
and do not predict gains for all files or configurations.

## Compatibility and CI

Preserve the complete api-surface.before.txt inventory, hook and advice
behavior, both navigation paths and Posframe 0.7 fallbacks. No timeout
or cancellation victim sleeps were found. No public removal is justified.
The six-job workflow has mutually exclusive test steps and four action
references matching actions.lock. The cancellation estimate assumes
overlapping runs. There are no hosted timings supporting a timeout,
cache or concurrency change. No workflow or lock update is needed.
