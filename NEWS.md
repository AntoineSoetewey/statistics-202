# statistics-202 NEWS

## Development version

- Added `CITATION.cff` and the DOI of the published JOSE paper
  (<https://doi.org/10.21105/jose.00372>) in the README
- Fixed `tests/testthat.R`, which used `test_check()` (only valid for
  packages), so that the tests can be run from the repository root
- Unit tests now expect the coercion warnings raised by `extract()` on
  non-numeric input
- Restored the missing v1.0.1 section of this file
- Added a GitHub Actions workflow that runs the tests on every push and pull
  request to `master`

## v2.0.0 (2026-12-02)

Release accompanying the JOSE paper, incorporating the remaining changes from
the peer review.

- Migrated hosting from shinyapps.io to Posit Connect Cloud; updated links to
  the live apps (README, sidebar footer) and removed the shinyapps.io
  deployment configuration
- Moved the link to the companion blog post to the top of the sidebar panel
  (AntoineSoetewey/statistics-101#18)
- Renamed the "Data:" heading above the data table to "Data Download:" to make
  clear that its buttons download the data (AntoineSoetewey/statistics-101#18)

## v1.0.1 (2026-05-26)

- Updated unit tests to cover app-specific logic only (`extract` and `validate_inputs` helper functions)

## v1.0.0 (2026-05-26)

First release, incorporating changes from the JOSE peer review.

- Added unit tests covering the `extract` helper function and simple linear regression computations
