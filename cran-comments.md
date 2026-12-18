## Submission

Update to coreval, from 0.4.0 on CRAN to 0.4.1.

## Why this update

The check results page shows ERRORs on most flavours since haven 2.6.0 reached
CRAN on 2 December 2026 (Kurt Hornik's email of 4 December asks for a fix by
9 January 2027). haven 2.6.0 attaches a `haven_meta` attribute to every column
it reads, and three tests compared such a column with `expect_equal()` against
a plain vector, so the attribute alone made them fail. They now compare the
values. The package's results were never affected.

The update also follows two rounds of fixes to the CORE 1.0 engine that the
bundled SDTM rules are written for; NEWS.md lists them.

Nothing is deprecated, removed or changed in the interface.

## Test environments

* Local: Windows 11, R 4.6.1, with haven 2.6.0
* Local: the test suite against the development versions of data.table
  (1.18.99), haven, jsonlite and testthat. It found one change ahead in
  data.table's CSV reading, now handled.
* win-builder: R-devel and R-release
* GitHub Actions: ubuntu-latest, macOS, Windows (R release)

## R CMD check results

Local, Windows 11, R 4.6.1, haven 2.6.0: 0 errors | 0 warnings | 0 notes.

win-builder, R-devel (2026-12-17 r91109) and R-release (4.6.2): Status OK.

## Notes for the reviewer

The package bundles published conformance rules and the reference metadata
they need, extracted at build time from three MIT-licensed repositories, each
at a pinned commit: CDISC's cdisc-open-rules and cdisc-rules-engine, and
Verisian's core-contributor. A few small reference tables (the FDA guides list,
the FDA Data Standards Catalog, ISO 3166 and GENC country lists) come from
Verisian's fork of the engine, under the same MIT notice as CDISC's.
`inst/COPYRIGHTS` names each bundled file and the repository it came from, and
reproduces the three MIT notices, which differ between repositories. Both rules
commits are recorded in the package too, and written into every findings file.

No CDISC API is contacted at build time or at run time, and nothing is
downloaded. CDISC's own engine requires an API key for the CDISC Library; this
package does not, and takes its data only from files committed to those public
repositories under MIT.

Two bundled components are not from those repositories, and `inst/COPYRIGHTS`
describes the terms of each:

* `inst/extdata/schema/xml/xhtml-1.1/` is the W3C's XHTML Schema modules,
  redistributed verbatim to validate XHTML offline. They carry the W3C's own
  perpetual grant to use, copy, modify and distribute, conditioned on the
  copyright notice and that paragraph appearing in all copies. The file
  carrying them, `xhtml-copyright-1.xsd`, ships with them, and the notice is
  reproduced in `inst/COPYRIGHTS` as well.
* `inst/extdata/js/jsonata.min.js` is the JSONata reference implementation,
  (c) IBM Corp., MIT. Many of the bundled USDM rules are written in that query
  language and there is no R implementation of it, so it is evaluated in
  QuickJSR's embedded JavaScript engine. The upstream minified build carries
  no copyright banner and the packaged LICENSE omits the copyright line its
  own terms refer to, so the notice was taken from the tagged source header
  and restored onto the bundled file.

Both are reached only through `Suggests` (`xml2`, `QuickJSR`); without those
packages the rules needing them are skipped with a reason rather than
answered.

Examples and tests write only to `tempdir()`.

The conformance harness that compares this package against the rules' own
published expected results is not part of the build. It lives in
`tests/conformance/` and is excluded via `.Rbuildignore`, because it needs
clones of the rules repositories that are far too large to ship.
