# Changelog for hcat

## Unreleased changes

## 0.2.0.0 — 2026-12-11

- Added `-h`/`--help` and `-V`/`--version` options; `--` ends the options.
- Invalid arguments and unreadable files give a short error message
  (exit code 2 and 1) instead of a raw exception.
- Build with GHC 9.10.3 on the `lts-24.71` snapshot; dependencies are declared
  in `package.yaml` instead of passed as `-package` flags.
- hcat no longer hangs on very small terminals (2 rows or fewer, or 0 columns).
- Empty files are shown as one empty page instead of crashing.
- Files that are not valid UTF-8 no longer crash hcat; invalid bytes are shown as `�`.
- The status line shows the file size in bytes.
- Terminal echo is restored when hcat exits, also after Ctrl-C.
- hcat quits at the end of its input and on Ctrl-D.
- hcat redraws when the terminal is resized and keeps the top line of the current page in view.
- Lines are wrapped by display width: tabs expand to 8-column stops, CJK characters and most emoji take two columns, combining marks none.
- Added a Makefile with build, test, install, uninstall, bump and clean targets.
