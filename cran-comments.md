## Submission status

inferguidR 0.1.0 is a new submission candidate. It imports infercalcR and
can be submitted only after infercalcR is accepted on CRAN or Bioconductor.

## Test environments

* Ubuntu 26.04.1, x86_64, R 4.6.2: full `R CMD build` and
  `R CMD check --as-cran`, 17 December 2026 UTC, including examples,
  tests, vignette rebuilding and PDF/HTML manuals.
* The exact same source archive also completed full `R CMD check --as-cran`
  under R-devel (15 December 2026, r91104) on 17 December 2026 UTC.
* All suggested packages were available. Both runs enabled the strict
  reference-comparison mode (`INFER_SUITE_FULL=true`) and used at most two
  test workers. All 26,561 test assertions passed in each run.
* Native Windows and macOS checks on the final revision remain to be
  verified before submission.

## R CMD check results

0 errors | 1 warning | 0 notes, on both R release and R-devel

* Incoming feasibility: infercalcR is not yet in the CRAN or Bioconductor
  software repositories. The check confirms its availability from the
  declared additional repository, <https://cttir.r-universe.dev>.

All remaining checks pass. The earlier reserved-DOI URL finding is absent,
and the R-devel documentation note for the classification-update
compatibility topic is resolved.

The installed size is about 6.8 Mb (R 2.0 Mb, help 1.7 Mb, advisor 1.2 Mb)
and may be reported on some platforms. The package ships a registry of
power-analysis procedures, versioned JSON Schemas and the method-advisor
rule set as structured data in `inst/`; these are needed at run time.

## Independent validation

Independent validation of the unchanged runtime code passed on R release
and R-devel: strict engine benchmarks, public numerical references,
registered-method coverage, inverse and sample-size boundaries, bounded
bootstrap calculations, and installed API/startup/report checks.

## Notes

* Optional packages in Suggests ('shiny', 'ggplot2', 'jsonvalidate',
  'Exact', 'pROC', 'yardstick' and others) are used conditionally, and the
  tests that need them skip when they are absent.
* Examples that build or export a full report take a few seconds each and
  are wrapped in `\donttest{}`; the interactive workbench example runs only
  in interactive sessions.
* Tests use at most two worker processes. The slowest validation test
  files skip on CRAN, so the tests finish in a few minutes; they run in
  full in continuous integration.
