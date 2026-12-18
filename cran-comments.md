## Resubmission

This is a resubmission addressing the feedback from Leonore Hochhauser:

- Changed `'Shiny'` to lowercase `'shiny'` in `DESCRIPTION` to match the
  case-sensitive package name.
- Reformatted all references in `DESCRIPTION` to `authors (year) <doi:...>` and
  `authors (year, ISBN:...)` (enclosing years in parentheses and omitting commas
  around the year), and spelled out `American Psychological Association (APA)`
  on first use.
- Added `"cph"` copyright holder role in `Authors@R`, declared `withr`, `stats`,
  and `utils` in `Imports`, and replaced internal `.Random.seed` / `globalenv()`
  and `setwd()` handling with scoped `withr` helpers.
- Incremented the package version from `0.1.0` to `0.1.1`.

## R CMD check results

0 errors | 0 warnings | 1 note

## Test environments

- win-builder (Windows Server 2022 x64, x86_64-w64-mingw32), R-release and R-devel
- Local macOS Tahoe 26.7.3 (aarch64-apple-darwin23), R 4.6.1 (`_R_CHECK_FORCE_SUGGESTS_=false R CMD check --as-cran`)
- GitHub Actions: windows-latest (R release), macos-latest (R release), ubuntu-latest (R release), ubuntu-latest (R devel)

## Check notes

- CRAN incoming feasibility reports `New submission`; this is expected for the
  initial CRAN release of `mlmr`.
- Author surnames in `DESCRIPTION` (`Bolker`, `Brockhoff`, `Bryk`, `Enders`,
  `Kenward`, `Kuznetsova`, `Maechler`, `Nakagawa`, `Raudenbush`,
  `Satterthwaite`, `Schielzeth`, `Tofighi`) are spelled intentionally.

## Downstream dependencies

There are no downstream dependencies (new submission).
