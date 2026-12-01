# Decisions

Choices that shaped the package, with the reasoning. Recorded so they aren't
silently re-litigated or accidentally reversed.

---

## A check needs a standard (decided 2026-11-05)

`check_study()` and `check_dataset()` stop when no standard is given and the
study does not declare one. Before, every standard's rules ran. On CDISC's
pilot SDTM study that was 74,954 findings against 48,276 with
`standard = "SDTMIG"`: 45 SEND and TIG rules added 26,678, among them a SEND
date rule with 16,730. A programmer who left out one argument got a report a
third of which did not apply, and nothing on screen said so. Both reference
engines refuse to run without a standard.

A USDM document and a CORE test case's `.env` declare a standard, and count as
giving one.

Rejected: working the standard out from the define.xml or TS (a define 1.0
says "CDISC SDTM 3.1.2", a version no rule targets, and TS rarely says
anything), and keeping the old behaviour with a warning at the top of the
report (a warning is read less often than the findings under it).

---

## Two rule sets, each run the way its own engine runs it (decided 2026-11-04)

CORE 1.0 (3 November 2026) moved the SDTMIG and FDA Business Rules to
Verisian's repository and engine, and left SEND, TIG and USDM with CDISC. Both
rule sets are bundled. An SDTM study is checked with
CORE 1.0's rules, a SEND or TIG study
with CDISC's (`rule_family()`, `build_rule_sets()`). A rule in both
repositories keeps both versions, the 1.0 one for SDTM and CDISC's for SEND
and TIG. CDISC's SDTM rules that 1.0 dropped run only with
`include_deprecated = TRUE`, because each has a 1.0 replacement and running
both reports one defect twice.

The two engines disagree on points of semantics (a missing column, pattern
anchoring, joins, blanks), and each rule's worked examples were graded by its
own engine, so a rule runs with its engine's semantics (`rule_engine()`,
`engine_is_core1()`). Every place the two differ is recorded in
REFERENCE-BEHAVIOUR.md with the engine source that settles it.

Rejected: running only CORE 1.0's rules (it covers no SEND, TIG or USDM), and
merging the two sets into one semantics (each set's examples then fail in the
other's places).

---

## Rules are data; operators are code

Every rule is driven by a data-defined registry (`inst/extdata/rules.rds`) plus
generic operator implementations. **Never write a per-rule check function.** If a
change requires touching R code to add a *rule*, something is wrong, only a
new *operator* justifies new code.

## No Python, no network, no `reticulate` at runtime

Rules ship inside the package as data, extracted at build time from a pinned
upstream commit. A user running `check_study()` needs no internet and no Python.

## Runtime imports stay at `data.table` + `haven`

`yaml` and `xml2` are build-time or `Suggests` only. `xml2` *is* used at runtime
by the define.xml reader, but reached through `requireNamespace()` so support
degrades gracefully when it's absent. **Do not promote it to `Imports`.**

## `data.table`, not `dplyr`, inside the evaluation loop

Per-rule evaluation runs across every domain of a study; the loop is hot.

## Load every domain once per study

Never re-read files per rule.

## Never fake a pass, and never fabricate a finding

A rule that cannot be evaluated is reported as **skipped, with a reason**, never
as a pass, and never as a confident finding.

This turned out to be the single most valuable rule in the project. The
"not a real column → literal text" fallback means any pseudo-column we can't
supply silently becomes a literal string, so a comparison like
`variable_label != "define_variable_label"` is true for *every* row, in the
conformant and non-conformant case alike. Three rules sat in the FAIL column
doing exactly that before a guard was added. Guard on the **built dataset**, not
a hard-coded rule-type list, so supplying the data later disables the guard
automatically.

## Two conformance denominators are reported, always

Some rules ship no reference output at all and can neither pass nor fail (the
scoreboards list them, with the reason). Counting them as failures understates
conformance; hiding them overstates
it. Report both, and say which is which.

## The conformance harness is the oracle: but only for what it covers

Prefer a differential test against CDISC's own `results.csv` over hand-reasoning
about whether an operator is "obviously correct."

**But treat the pass rate as a lower bound on defects, not a readiness signal.**
The fixtures are almost entirely unsplit datasets, so whole classes of real-world
input aren't exercised. A bug that silently disabled a third of the rule set on
split-domain studies produced *no* change in the pass rate. Two other real fixes
likewise moved it by zero.

## Deprecated and draft rules are a lower-value pool

Rules from `Deprecated/` once accounted for roughly half the failures. Their
fixtures predate current engine conventions, several
number records counting the CSV header row (one cites record 5 in a four-row
file). Treat a deprecated failure as presumed-stale until shown otherwise, and
prioritise Published rules.

## Verify every claim about the reference engine

A claim about upstream can come from reading a *different* snapshot than the
pinned commit this project uses. Every claim of the form "the reference does X"
must be checked against the pinned source before acting on it, whoever makes
it. This has caught real errors, including a bug whose severity had been
overstated.

## Test fixtures come from real upstream data

Copied verbatim from the upstream clone rather than hand-authored, so a test
can't drift into asserting our own misunderstanding. Bundled copies rename
`.env` to `_env`, see the note below.

## `.env` → `_env` in bundled fixtures

`R CMD check` flags shipped dot-files. Excluding them via `.Rbuildignore` (tried
first) silently broke every fixture-based test that depends on the declared
standard: under `devtools::test()` the file is read from the source tree and
works, but under `R CMD check` it's missing and `read_study()` quietly defaults
to "no declared standard". Tests kept passing, against silently wrong data.

**A "0 notes" check achieved by excluding files from the build is not the same as
a correct build.** Always verify that what got dropped does not matter.

## Controlled Terminology ships, and the version is never guessed (reversed 2026-09-13)

**This reverses the 2026-09-02 decision to leave CT out.** That decision rested
on a number that was wrong: CDISC's terminology caches are 438 MB, so bundling
looked impossible. Almost all of that is definitions, synonyms and preferred
terms no rule asks for. What conformance needs is the codelist and term
submission values, their C-codes, and the extensible flag. For **every one of
the published packages** that is 0.54 MB, because consecutive releases are
nearly identical and xz collapses the repetition.

The lesson is worth more than the megabytes: the blocker was never measured,
only assumed, and it stood for weeks.

Which version to use is not coreval's choice. Terminology moves between
releases: `SEX` gained `INTERSEX` and lost `UNDIFFERENTIATED`. Judging a study
against a version it never declared would invent violations and hide real ones.
So the version comes from the study's own TS (`TSVCDREF` names the publisher,
`TSVCDVER` the version), failing that from the define.xml's `def:Standards`,
and `ct_package` is the override for setting it by hand. A define listing
several releases gives a CORE 1.0 rule all of them, as that engine looks terms
up in every release it loads; CDISC's rules use the newest. With none of these,
those rules skip and say so. CDISC's engine does not guess either: without
`-ct`, some of its terminology operations raise.

Preferred terms are bundled in a file of their own, read only when a rule asks
for one, so a study with no such rule pays nothing for them. They are about as
large again as the rest of the terminology, which is why they are kept apart.

## `Depends: R (>= 4.1)` stays, though nothing needs it (decided 2026-09-12)

A pre-release audit noted the floor is stricter than the code requires, and
that is true: there is no native pipe and no lambda shorthand anywhere in
`R/` (checked mechanically), `data.table` needs only R >= 3.4 and `haven`
R >= 3.6.

It stays at 4.1 anyway. coreval has only been run on R 4.6, so lowering the
floor would claim compatibility that has never been executed - and a subtle
base-R behaviour difference would then fail in a user's session rather than in
a check. R 4.1 is from May 2021; the users this excludes are vanishingly few,
and the cost of being wrong is higher than the cost of being conservative.

Revisit only with a real multi-version check (R-hub can do 4.0/oldrel), not by
reasoning about it.

## Tracking state between runs is deferred, not forgotten

Two requested features both need something coreval has never had, state
carried from one run to the next, and both are deferred:

* **The Excel round trip is one-way.** `write_findings()` writes `Status`
  and `Notes`; nothing reads them back. A finding marked
  "expected, screen failure" therefore reappears at full volume on every
  run, so the noise never decreases for the one user who has already done
  the triage work.
* **No run-to-run comparison.** "What is new since yesterday" cannot be
  answered, which is the question that matters once a study is being cleaned
  iteratively.

They are one problem, not two: both need findings from a previous run to be
identified stably enough to match against the current one, which means a
finding needs an identity beyond its row position. That is the hard part, and
it is why neither is a small addition. Recorded so the gap is visible when
the next release is scoped; not scheduled.

## The Excel file is for people, the CSV files for programs (decided 2026-11-06)

The workbook's reader is often a reviewer who never saw the console, so it
holds four sheets in plain words: problems, records, what was not checked, and
every rule's result. The raw tables, which it held before, read like program
output: three rows per record, `$missing_expected_variables`, and 71 near
identical skip reasons. They stay in the CSV files, where a script expects
them, and in the result itself.

A six-sheet version was built first and was rejected as too much. The row
number was dropped from `Records` because subject and sequence find a record;
a dataset with no subject gives its row inside `Values`, since it has nothing
else. `Rules` was added because a rule that ran and found nothing appeared
nowhere, and "clean" could not be told from "never checked". A filtered file
says `ran, filtered out of this file`, never `no problems`.

Column widths and a frozen header need `openxlsx`, which `writexl` cannot do.
Not adopted: it would be a new `Suggests` for appearance alone.

## A version older than the rules is checked, with a note (decided 2026-11-06)

CORE has no rules for SDTMIG before 3.2, and CDISC's own pilot study is 3.1.2. Refused,
such a study could only be checked by leaving `version` out or by naming a version it
does not follow. It is checked against the oldest version with rules, and the report
and the file say so, since a rule added later may not apply. Only older versions: one
newer than the rules, or between two of them, is more likely a typo or a release
coreval has not caught up with, and stays refused. `list_rules()` answers what exists,
so it still refuses.
