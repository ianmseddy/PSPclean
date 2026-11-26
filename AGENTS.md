# PSPclean agent guide

Adapted from the PredictiveEcology `AI` repo template (https://github.com/PredictiveEcology/AI).

## Project

`PSPclean` is a standalone R package (not a SpaDES module) that sources and standardizes
permanent sample plot (PSP) data. Confirm default branch and fork/upstream status with
`git remote -v` and `git branch` before assuming. Climate-data retrieval scripts may live
outside this package; treat anything outside this folder as read-only unless told otherwise.

Standard R package layout: `DESCRIPTION`, `NAMESPACE` (roxygen2-generated), `R/`, `man/`,
`tests/testthat/`, `NEWS.md`. CI is `.github/workflows/R-CMD-check.yaml`.

## Conventions

- Document functions with roxygen2 `#'` blocks; test with testthat. Update `NEWS.md` and
  bump the `DESCRIPTION` dev version for user-visible changes.
- Use `data.table` and the base pipe `|>` (not `%>%`). Match the style already in the file.
- Use `Cache()`/`prepInputs()` (reproducible) for expensive or downloaded steps where already used.
- **Don't reformat or touch code unless asked.** Flag and justify any cleanup beyond the
  request and get approval first. For doc-only edits, change only comment/`#'` lines
  (check: `git diff <file> | grep '^[+-]' | grep -v '^[+-]#'` returns nothing).
- After any change, run `git diff` / `git diff --stat` and confirm only the requested
  changes are present.
- Document for ecologists and scientists, not software engineers: minimize jargon and
  define technical terms.
- Keep punctuation outside text formatting (**bold**. not **bold.**), unless part of a name.

## Guardrails

- Do not `git commit` unless explicitly instructed; draft the message and ask for sign-off.
- Stage specific paths only; never `git add -A`, `git add .` or `git add --all`.
- Never force-push or `git reset --hard`. Dry-run destructive commands first (`git clean -n`,
  list files before `rm`) and confirm.
- Check `pwd` before running shell commands.
- Anything outside this folder is read-only unless the user grants write access for a
  specific path (ask each time).

## AI-usage disclaimer

Add a one-line note to AI-assisted commit messages, issues, PRs, and docs, e.g.
"Drafted with assistance from GitHub Copilot CLI (Claude)."
