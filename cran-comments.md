## Resubmission

This is 1.7.1 again. The first submission (4 December) was cancelled on
11 December for lack of a reply to the question about update frequency: my
reply went to Uwe Ligges only and not to CRAN-submissions, my mistake. The
reply, repeated here:

**Why this update cannot wait for the usual interval.** After 1.7.0 was
accepted I found a typo in a tolerance category key for the package's main
species, *Ostrea edulis* (`quiniadella_spisula` for the benthic community
key). Survey data using the correct name scored as "unknown" (0.5) instead
of its real score, so results for the most commonly analysed species could
be wrong. 1.7.1 adds the correct key (keeping the misspelling as an alias)
and fixes two smaller errors found since. It also corrects published
citations in the documentation, which matters because the package is cited
in a paper now in submission. No tolerance values, functions, arguments or
dependencies change.

## R CMD check results

0 errors | 0 warnings | 3 notes

### Note 1: Package suggested but not available for checking: 'oce'

`oce` is listed in `Suggests` and is used only in `read_rdi_adcp()`, whose
examples are wrapped in `\dontrun{}`. The package is available on CRAN but is
not available on all check platforms. The dependency is genuinely optional and
the package functions correctly without it.

### Note 2: unable to verify current time

Standard infrastructure note on some check servers; not related to package code.

### Note 3: HTML validation of the manual (local macOS only)

`checking HTML version of manual` reports "<main> is not recognized" and similar
for every generated help page. It comes from the system `tidy` on macOS being
older than the HTML5 that R's help pages use; it is not caused by package
content and does not appear for packages checked on CRAN's Linux machines.

## Test environments

- Local macOS 26.6.2 (aarch64-apple-darwin20), R version 4.4.2 (2024-10-31),
  `R CMD check --as-cran` on the built tarball
- win-builder, R-release: TO RE-RUN before resubmitting (January 2027)
- win-builder, R-devel: TO RE-RUN before resubmitting (January 2027)

## Submission notes

This is version 1.7.1, a patch to 1.7.0 (on CRAN since 2 December 2026).

The reason for the short interval is given under Resubmission above.
Changes:

- Adds `inst/EVIDENCE.csv`, which lists the published source (or the lack of
  one) behind each checked tolerance value.
- Corrects citations in the tolerance notes, `inst/REFERENCES.md` and code
  comments, and adds the TICON citation to `inst/COPYRIGHTS`.
- Bug fix: the *Ostrea edulis* benthic community key was misspelled
  (`quiniadella_spisula`), so data using the correct name scored as unknown.
  The correct key is added and the old spelling kept as an alias.
- The `data_quality` label of one species changes (medium -> low), which
  affects only `compare_species(min_data_quality = )` filtering.
- `assess_gear_feasibility()` reversed the sign of depth against its own
  documentation; `sensitivity_analysis()` scored categorical background
  variables as unknown. Both are fixed; suitability scores are unchanged.

No tolerance values, functions, arguments or dependencies change.

Reverse dependencies: none on CRAN.
