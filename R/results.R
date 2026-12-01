# Collects the `name` fields referenced in a Check tree, in order of first
# appearance. Used as the fallback Output Variables set when a rule's
# Outcome doesn't specify one explicitly - confirmed against a real rule
# (CORE-000001 has no `Output Variables`, and its reference results.csv
# lists exactly its two Check condition names, in Check order: IECAT then
# IEORRES).
#
# `$`-prefixed Operations bindings count too, as they do in both engines
# (_extract_targets_from_conditions, rule_processor.py; get_target_columns,
# compiler/targets.py: "$operation outputs always count as present"). Left
# out, a rule whose Check names only a binding had nothing to report:
# CORE-000579 found an empty dataset and reported nothing, and passed.
#' Collect the `name` fields referenced in a Check tree, in first-appearance order
#' @param check A Check node (or `NULL`).
#' @param names_seen Accumulator of names collected so far.
#' @return A character vector of names, `$`-prefixed Operations bindings included.
#' @noRd
collect_check_names <- function(check, names_seen = character(0)) {
  if (is.null(check)) {
    return(names_seen)
  }
  if (!is.null(check$name) && is.character(check$name)) {
    if (!(check$name %in% names_seen)) {
      names_seen <- c(names_seen, check$name)
    }
  }
  for (key in c("all", "any", "not")) {
    sub <- check[[key]]
    if (!is.null(sub)) {
      if (is.list(sub) && is.null(names(sub))) {
        for (item in sub) names_seen <- collect_check_names(item, names_seen)
      } else {
        names_seen <- collect_check_names(sub, names_seen)
      }
    }
  }
  names_seen
}

# The exact, ordered set of columns a rule's findings should report -
# getting this wrong (wrong set OR wrong order) fails a differential test
# even when the underlying violation logic is correct.
#' Determine a rule's ordered Output Variables (declared, or inferred from its Check)
#' @param rule A rule record.
#' @param domain Domain code, used to resolve `"--"` templates.
#' @return A character vector of resolved variable names.
#' @noRd
get_output_variables <- function(rule, domain) {
  declared <- rule$outcome[["Output Variables"]]
  raw <- if (!is.null(declared)) declared else collect_check_names(rule$check)
  resolve_var_name(raw, domain)
}

# The rule types check_study() will actually run. Each one needs a
# genuinely different "what is one row" model, all of which
# prepare_dataset_for_rule() already builds (see its own comment) - this
# list exists so a rule type is run only when that modelling is DELIBERATE,
# rather than defaulting every unrecognised type down the record-level path
# where its pseudo-field names silently resolve to literal text.
#
# The two "against Define XML" types are included: define.xml IS read (see
# R/define.R), and evaluate_rule() refuses per-study when the study has no
# define.xml or `xml2` is missing, so a rule is skipped with a reason
# rather than evaluated against absent columns.
#
# "Define Item Metadata Check against Library Metadata" is included too:
# both halves it needs - define.xml and the Library's own variable metadata
# - are now available, and evaluate_rule() still refuses per study when the
# study has no define.xml.
#' Rule types `check_study()` can evaluate
#' @param rule_type A rule's `rule_type` string.
#' @return `TRUE` if `check_study()` should evaluate rules of this type.
#' @noRd
rule_type_is_supported <- function(rule_type) {
  isTRUE(rule_type %in% c(
    "Record Data",
    "Domain Presence Check",
    "Domain Presence Check against Define XML",
    "Dataset Metadata Check",
    "Variable Metadata Check",
    "Variable Metadata Check against Library Metadata",
    "Variable Metadata Check against Define XML",
    "Value Check with Variable Metadata",
    "Value Check with Dataset Metadata",
    "Define Item Metadata Check against Library Metadata",
    "Dataset Contents Check against Define XML",
    "Define Item Metadata Check",
    "Value Check against Define XML VLM",
    "Value Check against Library Metadata",
    "Global Value Check with Variable Metadata",
    "STF Metadata Check",
    # These two are conjunctions of types already listed, evaluated by the same
    # machinery, and they were missing only because nobody added them. The
    # conformance harness had been running them all along while check_study()
    # refused to, so the scoreboard carried two passes a user could never get.
    # Both are graded against CDISC's own fixtures and match.
    "Value Check against Define XML Variable",
    "Variable Metadata Check against Define XML and Library Metadata",
    # A whole check written as one JSONata expression over a USDM study
    # document rather than as a Check block. run_checks() runs these once per
    # study against the document, not per dataset, and a study that is not a
    # USDM document is never offered them. See op_jsonata.R.
    "JSONata"
  ))
}

#' An empty findings table with the correct columns
#' @return A zero-row [data.table::data.table()] with columns `Dataset`, `Record`, `Variable`, `Value`.
#' @noRd
empty_findings <- function() {
  data.table::data.table(
    Dataset = character(0), Record = integer(0),
    Variable = character(0), Value = character(0)
  )
}

# A rule's `Grouping_Variables` field (only present for Sensitivity: Group
# rules, e.g. CORE-000888's "SETCD") collapses one finding per GROUP rather
# than per record - confirmed against CORE-000888's real fixtures: a
# 3-record SETCD group where every record shares the same (grouped-binding-
# derived) violation result reports exactly ONE finding, at the group's
# first violating row.
#' Collapse per-row violations to one flagged row per distinct `grouping_vars` group
#' @param dataset The dataset that was checked.
#' @param violations Logical vector, one element per row.
#' @param grouping_vars Raw (possibly `"--"`-templated) grouping column name(s).
#' @param domain Domain code, used to resolve `"--"` templates.
#' @return An integer vector of row indices: the first violating row of each distinct group.
#' @noRd
group_first_violations <- function(dataset, violations, grouping_vars, domain) {
  violating_idx <- which(violations)
  resolved <- resolve_var_name(grouping_vars, dataset_wildcard(dataset, domain))
  resolved <- resolved[resolved %in% names(dataset$data)]
  if (length(resolved) == 0 || length(violating_idx) == 0) {
    return(violating_idx)
  }
  key <- do.call(paste, c(lapply(resolved, function(v) dataset$data[[v]]), sep = "\x1f"))[violating_idx]
  violating_idx[!duplicated(key)]
}

# Assembles one rule's findings for one dataset into the long format used by
# CDISC's own results.csv: one row per (Record, Variable), or for
# Sensitivity: Dataset rules, one row per Variable with Record blank (NA)
# and Value taken from the first violating record - the shape confirmed
# directly against real reference output (e.g. CORE-000864). Sensitivity:
# Group rules (see group_first_violations()) report the same
# one-row-per-(Record, Variable) shape as ordinary Record-sensitivity, just
# collapsed to one Record per group first.
#' Assemble one rule's findings for one dataset into the long results.csv format
#' @param rule A rule record.
#' @param dataset The dataset that was checked (post Match Datasets joins).
#' @param domain Domain code.
#' @param violations Logical vector from `evaluate_check()`, one element per row.
#' @param bindings Operations bindings for the rule (see `operation_bindings_for_rule()`),
#'   needed only when a `$`-prefixed Operations binding is itself declared as an
#'   Output Variable (e.g. CORE-000888's `$txparmcd`).
#' @return A [data.table::data.table()] with columns `Dataset`, `Record`, `Variable`, `Value`.
#' @noRd
assemble_findings <- function(rule, dataset, domain, violations, bindings = list(),
                              max_records = Inf) {
  output_vars <- unique(get_output_variables(rule, dataset_wildcard(dataset, domain)))
  # An Output Variable that isn't a real column of THIS domain's dataset
  # (e.g. "POOLID" for a rule whose Check covers both USUBJID- and
  # POOLID-keyed domains, or a domain simply lacking a variable another
  # domain has) is still reported - as the reference engine's own literal
  # text "Not in dataset" - not silently dropped from the findings row.
  # Confirmed against CORE-000750's real fixture: AE's findings report
  # `USUBJID = "Not in dataset"` (AE is POOLID-keyed) right alongside
  # CM's findings reporting `POOLID = "Not in dataset"` (CM is
  # USUBJID-keyed) for the exact same rule. An unresolvable `$`-prefixed
  # Operations binding is the one exception that's still dropped entirely,
  # since a binding either resolves for the whole rule or doesn't exist as
  # a concept at all.
  output_vars <- output_vars[!startsWith(output_vars, "$") | output_vars %in% names(bindings)]
  if (length(output_vars) == 0 || !any(violations)) {
    return(empty_findings())
  }

  # Known limitation: a numeric value is reformatted via as.character() here,
  # which loses the source text's original formatting (e.g. "0.0" in the
  # source CSV becomes R double 0, printed back as "0", not "0.0"). Fixing
  # this needs read_study() to carry the raw source text alongside the
  # parsed numeric value specifically for reporting - not done yet.
  #
  # A second, separate known limitation: a `$`-prefixed Output Variable
  # bound to a `distinct` Operations set (e.g. CORE-000888's `$txparmcd`)
  # is reported here as a sorted Python-list-repr string
  # (e.g. "['ARMCD', 'PLANFSUBxxx', 'SPGRPCD']"). The reference engine's own
  # set iteration order is Python's, which is not alphabetical and not
  # reproducible from R - so this can format correctly (right elements)
  # without matching the reference's exact element ORDER byte-for-byte.
  format_binding_value <- function(x, set = FALSE) {
    if (is.list(x)) x <- x[[1]]
    # 200000, not 2e+05, in a single value and in a set alike.
    if (is.numeric(x)) x <- ifelse(is.na(x), NA_character_, json_text(x))
    if (length(x) != 1 || isTRUE(set)) {
      return(paste0("[", paste(sprintf("'%s'", x), collapse = ", "), "]"))
    }
    if (is.na(x)) "" else as.character(x)
  }
  # One value vector per output variable, for a whole set of rows at once.
  #
  # This used to run per (row, variable): `is_relrec_wildcard(v)` is a grepl,
  # `resolve_relrec_wildcard_value()` rebuilt the entire RELREC lookup, and
  # `v %in% names(...)` scanned the column names - all three repeated for
  # every violating record. On a 100 000-row dataset that was 29% of the whole
  # check. What kind of thing a variable IS does not change between rows, so
  # it is decided once here.
  core1 <- identical(rule_engine(rule), "core1")
  values_for <- function(v, rows) {
    n <- length(rows)
    if (startsWith(v, "$")) {
      resolved <- resolve_binding(bindings[[v]], dataset)
      # A grouped binding this dataset cannot be joined to (it lacks the
      # group columns) resolves to NULL. Returned as no values at all, the
      # other variables' values were recycled into its place and each record
      # was shown with another's.
      if (is.null(resolved)) {
        return(rep("", n))
      }
      # A LIST holds one collection per row, so take that row's. An atomic
      # vector is ONE collection shared by every row (the same distinction
      # as_row_collections() makes), so the whole vector is the value.
      # Indexing it by row number took element 1 of a 17-element set and
      # reported that single name as if it were the finding - so
      # "$expected_variables = RFSTDTC" was shown when RFSTDTC was merely the
      # first of seventeen expected variables, and the ones actually missing
      # were never named at all.
      if (is.list(resolved)) {
        set <- isTRUE(bindings[[v]]$set)
        return(vapply(rows, function(r) format_binding_value(resolved[r], set), character(1)))
      }
      # A grouped or per-row binding is aligned to the rows whatever its type:
      # a numeric aggregate (CORE-002062's maximum value length) is one number
      # per row, not one set. Reading it as a set printed all 644 030 of
      # SUPPLB's numbers into each of its findings.
      if (!identical(bindings[[v]]$kind, "scalar")) {
        x <- resolved[rows]
        out <- json_text(x)
        out[is.na(x)] <- ""
        return(out)
      }
      return(rep(format_binding_value(resolved, isTRUE(bindings[[v]]$set)), n))
    }
    # The dataset's name is no column of it, and never "not in dataset".
    if (identical(v, "dataset_name") && !(v %in% names(dataset$data))) {
      return(rep(domain, n))
    }
    x <- if (is_relrec_wildcard(v)) {
      resolve_relrec_wildcard_value(v, dataset, for_display = TRUE)[rows]
    } else if (!(v %in% names(dataset$data))) {
      # CORE 1.0 finds a column whatever the case it is named in
      # (models/sql/table_schema.py), so the `domain` CORE-002000 reports is
      # the dataset's DOMAIN.
      hit <- if (core1) match(toupper(v), toupper(names(dataset$data))) else NA_integer_
      if (is.na(hit)) {
        return(rep("Not in dataset", n))
      }
      dataset$data[[hit]][rows]
    } else {
      dataset$data[[v]][rows]
    }
    # A missing NUMERIC value's `as.character()` is `NA_character_`, not `""`
    # - this package's own blank contract (see read.R) says a numeric blank is
    # `NA` internally but must report as `""`, matching how a missing
    # character column already reports (its blank is already `""`, never
    # `NA`). Left uncorrected, a violation on a row with a missing numeric
    # Output Variable would emit the literal text "NA". Numbers go through
    # number_text(): as.character() writes 200000 as "2e+05".
    # A collection per row, such as a codelist's codes, CORE 1.0 writes
    # comma-joined (format_metadata_dict(), store.py), not as R's c(...).
    if (core1 && is.list(x)) {
      x <- vapply(x, function(e) paste(e, collapse = ","), character(1))
    }
    out <- json_text(x)
    out[is.na(x)] <- ""
    out
  }

  # Rows down, variables across, then read back record-major so each record's
  # variables stay together - the order assemble_findings() reports in.
  values_matrix <- function(rows) {
    do.call(rbind, lapply(output_vars, values_for, rows = rows))
  }
  value_at <- function(row) {
    vapply(output_vars, values_for, character(1), rows = row)
  }

  # A Match Datasets join can explode one original row into several (see
  # match_datasets.R): `Record` must report the ORIGINAL row number, and
  # the reported Value must come from whichever exploded row actually
  # violated (e.g. the one matched SE record whose date window fit),
  # never an arbitrary/first exploded copy.
  row_id <- dataset$data$.coreval_row_id
  record_of <- function(exploded_row) if (is.null(row_id)) exploded_row else row_id[exploded_row]

  # A "Domain Presence Check" is inherently a whole-study-level FACT (does
  # this domain exist anywhere?), never a per-record concept, regardless of
  # what its own `Sensitivity` field happens to say - confirmed against
  # every currently-passing rule of this type (all declare Sensitivity:
  # Dataset), while CORE-000183/CORE-000188 are the only two that instead
  # (evidently by authoring inconsistency, not intent) say Sensitivity:
  # Record despite reporting the exact same blank-Record, single-fact shape
  # under the "STUDY" sentinel dataset.
  if (isTRUE(rule$sensitivity %in% c("Dataset", "Study")) || identical(rule$rule_type, "Domain Presence Check")) {
    first_row <- which(violations)[1]
    data.table::data.table(
      Dataset = domain, Record = NA_integer_,
      Variable = output_vars, Value = value_at(first_row)
    )
  } else {
    exploded_rows <- if (identical(rule$sensitivity, "Group") && !is.null(rule$grouping_variables)) {
      group_first_violations(dataset, violations, rule$grouping_variables, domain)
    } else {
      which(violations)
    }
    records <- record_of(exploded_rows)
    # One finding per original record, or for a grouped rule one per group:
    # those are already one row each, and several groups can share a record.
    # CORE-002062 groups a one-row-per-value table by variable, and every
    # variable's first row is record 1, so deduplicating by record merged a
    # SUPPAE's seven findings into one.
    grouped <- identical(rule$sensitivity, "Group") && !is.null(rule$grouping_variables)
    # A table with one row per value (variable_name, variable_value) holds
    # several findings on one record, one per variable: deduplicated by
    # record, CORE-002123 reported RACE = "PURPLE" and dropped AGEU =
    # "DECADES" from the same DM record.
    per_value <- "variable_name" %in% names(dataset$data) && "variable_value" %in% names(dataset$data)
    key <- if (per_value) paste(records, dataset$data$variable_name[exploded_rows], sep = "\x1f") else records
    keep <- if (grouped) rep(TRUE, length(records)) else !duplicated(key)
    exploded_rows <- exploded_rows[keep]
    records <- records[keep]
    if (length(exploded_rows) == 0) {
      return(empty_findings())
    }

    # A rule can flag every row: a missing EPOCH on a 200 000-row LB is
    # 200 000 identical findings. Nobody reads them, Excel cannot hold them
    # (its limit is ~1 048 576 rows), and building them dominated the run. Keep
    # the first `max_records` and carry the TRUE count alongside, so the report
    # can say "200 000 records (showing the first 1 000)" rather than quietly
    # under-reporting.
    records_found <- length(records)
    if (is.finite(max_records) && records_found > max_records) {
      exploded_rows <- exploded_rows[seq_len(max_records)]
      records <- records[seq_len(max_records)]
    }

    # One data.table for the whole set, not one per violating record. The
    # per-record version allocated a data.table per row and rbindlist'ed
    # thousands of them, which was over half the remaining runtime of a
    # check once the date operators stopped dominating.
    #
    # value_at() returns one value per output variable, so stacking those
    # columns gives a matrix of (variable x record). Reading it in column
    # order yields record 1's variables, then record 2's - exactly the order
    # rep(records, each =) and rep(output_vars, times =) produce.
    values <- values_matrix(exploded_rows)
    out <- data.table::data.table(
      Dataset = domain,
      Record = rep(records, each = length(output_vars)),
      Variable = rep(output_vars, times = length(exploded_rows)),
      Value = as.vector(values)
    )
    attr(out, "records_found") <- records_found
    # How many of those were kept. Not the number of distinct Records: a
    # grouped rule can report several groups on one record (CORE-002062 puts
    # all seven of a SUPPAE's on record 1), which read as six cut off.
    attr(out, "records_kept") <- length(records)
    out
  }
}

# Programmers find a record by subject and sequence number, not by its row in
# the file; both reference engines report them. Read from the ORIGINAL record
# the finding names, so a joined or per-value table cannot lend one record's
# subject to another. Blank where the row is not a record: a dataset-level
# finding (no Record), a rule over variable or dataset metadata (its Record
# numbers a row of that table), or a dataset without the column.
#' Add the record's USUBJID and --SEQ to one rule's findings for one dataset
#' @param findings Findings from [assemble_findings()].
#' @param dataset The study's dataset the findings are filed under, as read.
#' @param domain The dataset's key.
#' @param rule The rule.
#' @return `findings` with `USUBJID` and `SEQ` after `Record`.
#' @noRd
add_record_keys <- function(findings, dataset, domain, rule) {
  n <- nrow(findings)
  usubjid <- rep(NA_character_, n)
  seq_no <- rep(NA_real_, n)
  data <- dataset$data
  is_metadata <- grepl(METADATA_RULE_TYPES, rule$rule_type %||% "") || rule_groups_by_variable(rule)
  if (n > 0 && !is.null(data) && !is_metadata) {
    rec <- findings$Record
    ok <- !is.na(rec) & rec >= 1L & rec <= nrow(data)
    if ("USUBJID" %in% names(data)) {
      usubjid[ok] <- json_text(data$USUBJID[rec[ok]])
    }
    seq_var <- resolve_var_name("--SEQ", dataset_wildcard(dataset, domain))
    if (seq_var %in% names(data)) {
      seq_no[ok] <- suppressWarnings(as.numeric(data[[seq_var]][rec[ok]]))
    }
  }
  data.table::set(findings, j = "USUBJID", value = usubjid)
  data.table::set(findings, j = "SEQ", value = seq_no)
  findings
}

# CORE 1.0 checks many variables in one go by turning a dataset into a table
# of one row per value: `variable_name` (the column) and `variable_value` (its
# value on the record). Reported as they come, a finding read
# `variable_name = "RFSTDTC", variable_value = "2024-13-01"`, and Variable was
# "variable_value", so asking for RFSTDTC's problems found none. Each finding
# is put back in the form every other rule reports: `RFSTDTC = "2024-13-01"`.
# Only what the user gets changes; the conformance harness grades
# evaluate_rule(), which keeps 1.0's own shape to compare with 1.0's answers.
#' Report a per-value finding as the variable it is about
#' @param findings One rule's findings for one dataset, from
#'   [assemble_findings()]: one block of rows per finding, one row per Output
#'   Variable.
#' @return `findings`, each `variable_value` row renamed to the variable its
#'   `variable_name` row names, and the `variable_name` row dropped.
#' @noRd
fold_value_rows <- function(findings) {
  vars <- unique(findings$Variable)
  if (!all(c("variable_name", "variable_value") %in% vars) || nrow(findings) %% length(vars) != 0) {
    return(findings)
  }
  block <- rep(seq_len(nrow(findings) / length(vars)), each = length(vars))
  name_row <- findings$Variable == "variable_name"
  named <- findings$Value[name_row][match(block, block[name_row])]
  value_row <- findings$Variable == "variable_value" & !is.na(named) & nzchar(named) &
    named != "Not in dataset"
  findings$Variable[value_row] <- named[value_row]
  # A variable_name row is dropped only where its value row took the name.
  drop <- name_row & block %in% block[value_row]
  findings[!drop]
}

#' Check a whole study against CDISC Open Rules
#'
#' Runs every rule that applies to every dataset in the study, including the
#' ones that compare datasets against each other. Use this once the datasets
#' exist as files; to check a single dataset while you are still writing the
#' code that builds it, see [check_dataset()].
#'
#' Findings come back one row per (dataset, record, variable), pointing at the
#' exact spot. Some rules ask about a dataset as a whole rather than a
#' particular row - those leave `Record` blank. A few ask about the study as a
#' whole, such as "is DM present at all?"; those are answered once and reported
#' under `Dataset = "STUDY"` rather than repeated for every domain.
#'
#' Rules comparing against a define.xml do run, as long as the study has one and
#' the `xml2` package is installed. Without both, they are skipped with a reason
#' instead of being run against columns that are not there, which would report
#' problems that do not exist. The same goes for any rule needing an operator or
#' join coreval does not implement yet.
#'
#' @param study A study folder path, or a study object from [read_study()].
#'   Passing the path is the usual way; reading first is only worth it when
#'   you want to check the same large study more than once without re-reading
#'   it, or to look at what was parsed.
#' @param standard Required. The standard the data follows, e.g. `"SDTMIG"`,
#'   `"SENDIG"` or `"TIG"`; [list_rules()] shows the rest. Rules are written
#'   per standard, and a study checked against all of them gets SEND and TIG
#'   problems reported on SDTM data, so coreval will not run without it, as
#'   CDISC's and Verisian's engines will not. A CORE test case that declares
#'   its standard in a `.env` file needs no argument.
#' @param version The standard's version, e.g. `"3.4"`. Needs `standard`
#'   too, since a bare version is ambiguous across standards. A version older
#'   than any the rules are written for, such as SDTMIG 3.1.2, is checked
#'   against the oldest that has rules, and the report says so.
#' @param substandard For `standard = "TIG"` only, and required there:
#'   whether the tobacco study is `"SDTM"` (clinical), `"SEND"` (nonclinical)
#'   or `"ADaM"`. A TIG rule's use case covers different datasets in each, so
#'   CDISC's engine will not check a TIG study without it, and neither will
#'   coreval.
#' @param use_case Optional use case (e.g. `"INDH"`) to further filter
#'   which rules apply, as in [list_rules()].
#' @section Progress:
#' A large study takes long enough that silence looks like a hang, so an
#' interactive session shows a progress bar naming the domain being checked
#' and how far through the study it is:
#'
#' ```
#'   AE        4/7  |=====================       |  75%
#' ```
#'
#' The percentage is weighted by how many records each domain holds, not by a
#' plain count of rules, because a check against a 161,600-row `AE` costs
#' hundreds of times one against a 200-row `SJ`. It tracks elapsed time
#' closely but is still an estimate - rules differ in cost among themselves
#' too - so treat it as "roughly how far through", not a clock.
#'
#' It is off in scripts and non-interactive runs, where it would only clutter
#' a log. Turn it on or off with `options(coreval.progress = TRUE)` or
#' `FALSE`.
#' @param max_records Most records to keep per rule, default 1000. A rule can
#'   flag every row - a missing `EPOCH` on a 200 000-row `LB` is 200 000
#'   identical findings, more than Excel can hold. The true count is kept in
#'   `truncated` and the report shows it, so nothing is under-reported. Use
#'   `Inf` for every record.
#' @param usdm Check a USDM study design document. `FALSE` by default, and
#'   only used when `study` is a folder path; see [read_study()].
#' @param ct_package Which CDISC Controlled Terminology package the study
#'   follows, e.g. `"sdtmct-2026-03-27"`. Rules that ask whether a value is a
#'   legal term need this, and are skipped with a reason without it - coreval
#'   will not pick a version for you, because terminology changes between
#'   releases and judging a study against one it never declared would both
#'   invent violations and hide real ones. Every package CDISC's engine carries,
#'   from 2014 on, is bundled; `list_ct_packages()` shows them.
#' @param include_deprecated Also run retired rules: those CDISC has
#'   deprecated, and, for an SDTM study, CDISC's SDTM rules that CORE 1.0 no
#'   longer carries. `FALSE` by default: a retired rule has a current
#'   replacement, so running both can report the same defect twice.
#' @return An object of class `coreval_result`, holding three tables. Because
#'   it has a class, typing the result's name prints a readable report rather
#'   than dumping the list, and provenance rides along as attributes:
#'   `checks_run`, `ran` (each rule and dataset checked, one row per check),
#'   `domains`, `excluded_by_standard`, and `define_only`
#'   (`TRUE` when the folder held a define.xml and no datasets, so only the
#'   rules comparing the define with the study ran).
#'
#'   * `findings` - what is wrong. One row per affected record and variable, with `Dataset`,
#'     `Record` (its row in the file, or for a rule about the variables
#'     themselves, such as a type or label check, the variable's position),
#'     `USUBJID` and `SEQ` (its subject and
#'     `--SEQ`, blank where the dataset has none or the row is not a record),
#'     `Variable`, `Value`, the `issue` in words, its `triage` and `rule_id`.
#'     `Not in dataset` under `Value` means the rule wanted a variable you do
#'     not have, which is usually the finding itself.
#'   * `skipped` - what could not be checked, with a `reason` for each. Read
#'     this one: an empty `findings` table can mean clean data *or* rules that
#'     never ran, and they look identical otherwise. Reasons include a dataset
#'     the study does not have, a missing Define-XML, and a controlled
#'     terminology version that neither the study nor `ct_package` names.
#'     Nothing skipped is ever counted as a pass.
#'   * `truncated` - rules that flagged more records than `max_records` kept,
#'     with how many they really found.
#' @examples
#' dir <- tempfile("coreval_study_")
#' dir.create(dir)
#' haven::write_xpt(data.frame(USUBJID = c("1", "2"), AGE = c(30, 65)), file.path(dir, "dm.xpt"))
#'
#' result <- check_study(dir, standard = "SDTMIG")
#' result$findings
#' unlink(dir, recursive = TRUE)
#' @export
check_study <- function(study, standard = NULL, version = NULL,
                        use_case = NULL, max_records = 1000,
                        include_deprecated = FALSE, ct_package = NULL,
                        usdm = FALSE, substandard = NULL) {
  substandard <- validate_substandard(standard, substandard)
  old_sub <- .coreval_env$substandard
  .coreval_env$substandard <- substandard
  on.exit(.coreval_env$substandard <- old_sub, add = TRUE)
  older <- older_version(standard, version)
  if (!is.null(older)) version <- older$version
  validate_check_args(standard = standard, version = version,
                      max_records = max_records, use_case = use_case,
                      include_deprecated = include_deprecated)
  # Take the folder directly. Requiring read_study() first made people call
  # two functions to do one thing, for no benefit in the common case.
  if (!isTRUE(usdm) && !isFALSE(usdm)) {
    stop("`usdm` must be TRUE or FALSE.", call. = FALSE)
  }
  folder <- NULL
  if (is.character(study)) {
    if (length(study) != 1) {
      stop("`study` must be one folder path, or a study from read_study().", call. = FALSE)
    }
    if (!dir.exists(study)) {
      stop(
        "no such folder: ", study,
        if (file.exists(study)) " (that is a file - use check_dataset() for a single dataset)",
        call. = FALSE
      )
    }
    folder <- study
    # Refused before reading, which can take a minute on a large study. A
    # USDM document declares its standard itself, so that waits for the read.
    if (!isTRUE(usdm)) {
      require_standard(standard, read_env_standard(folder)$product)
    }
    study <- read_study(study, usdm = usdm)
    # No USDM document in the folder: asking for a standard, which a USDM
    # check does not need, pointed at the wrong fix.
    if (isTRUE(usdm) && is.null(standard) &&
        !identical(study$standard$product, "USDM")) {
      stop("usdm = TRUE, but no USDM study design document (.json) was found in '",
           folder, "'. Point check_study() at the folder that holds it.", call. = FALSE)
    }
  }
  # Anything that is not a study object went straight through to run_checks(),
  # where `names(study$datasets)` is NULL, nothing runs, and the result prints
  # "Nothing to fix in the 0 checks that ran." A data frame passed by mistake
  # (check_dataset()'s argument, not this one), or a NULL left by an earlier
  # failed step, was therefore reported as clean data. That is the one thing
  # this package must never do.
  # Checked before anything reads `study$...`: a number reached the CT lookup
  # first and died there with "$ operator is invalid for atomic vectors".
  if (!is.list(study) || is.null(study$datasets)) {
    stop(
      "`study` must be a folder path, or a study object from read_study(). ",
      "To check a single dataset or data frame, use check_dataset().",
      call. = FALSE
    )
  }
  # A list of data frames is the natural thing to build by hand, and it died
  # deep inside with "the condition has length > 1".
  # Empty is allowed: a folder holding only a define.xml is checked in part.
  shaped <- is.list(study$datasets) && (length(study$datasets) == 0 || (!is.null(names(study$datasets)) &&
    all(vapply(study$datasets, function(d) is.list(d) && is.data.frame(d$data), logical(1)))))
  if (!shaped) {
    stop("`study$datasets` must be a named list of datasets, each list(data = <data frame>, ",
         "meta = ...), as read_study() returns. Read a folder with read_study(), or check one ",
         "data frame with check_dataset().", call. = FALSE)
  }
  require_standard(standard, study$standard$product)
  # Applied before the terminology is resolved: the family (sdtmct or
  # sendct) follows the standard, and a SEND study checked with
  # standard = "SENDIG" was judged against SDTM terminology.
  # An explicitly supplied standard overrides whatever the study declares
  # about itself, the same way it does in check_dataset(). Without this,
  # check_study()'s own report told the reader to pass `standard = "SDTMIG"`
  # and there was no such argument to pass it to.
  if (!is.null(standard)) {
    # The version a study declares stays when `standard` names the same
    # product: dropping it ran the rules of every version of that standard.
    same <- identical(toupper(standard), toupper(study$standard$product %||% ""))
    study$standard <- list(
      product = toupper(standard),
      version = version %||% (if (same) study$standard$version) %||% NA_character_
    )
  } else if (!is.null(version)) {
    study$standard$version <- version
  }
  study$version_note <- older$note
  # Carried on the study so every operation can reach it without threading an
  # argument through each layer. Checked here rather than at first use, so a
  # typo is reported once and immediately instead of as a skip reason on every
  # rule that needed it.
  if (!is.null(ct_package)) {
    study$ct_package <- validate_ct_package(ct_package, study$standard$product, substandard)
  } else if (is.null(study$ct_package)) {
    # The study usually says so itself, in TS. Asking the caller for something
    # already recorded in the data would be the same mistake as making them
    # declare the standard.
    #
    # A Define-XML 2.1 declares it too, in def:Standards. TS comes first
    # because it is the study's own statement about the data, where the define
    # describes the metadata that accompanies it; when TS is absent or cites no
    # CDISC version, the define is still a declaration and beats guessing.
    study$ct_package <- ct_package_from_ts(study)
    if (is.null(study$ct_package)) {
      study$define_ct_packages <- ct_packages_from_define(study)
      study$ct_package <- ct_package_from_define(study)
    }
  }
  # A folder with a define.xml and no datasets yet is checkable in part: the
  # rules comparing the define with what the study contains can run. With
  # neither there is nothing to check.
  if (length(study$datasets) == 0 && is.null(study$define)) {
    stop(no_datasets_message(folder), call. = FALSE)
  }
  run_checks(
    study,
    use_case = use_case, require_referenced_domains = FALSE,
    max_records = max_records, include_deprecated = include_deprecated
  )
}

#' Draw the one-line progress indicator
#'
#' `utils::txtProgressBar()` ignores its `label` argument, so naming the domain
#' being checked means drawing the line here. Carriage return and no newline,
#' so it overwrites itself; `run_checks()` prints the closing newline on exit.
#'
#' @param done,total Progress, in the caller's own weighting.
#' @param domain Domain currently being checked.
#' @param index,n Which domain this is, and how many there are.
#' @param width Bar width in characters.
#' @return `invisible(NULL)`, called for the side effect.
#' @noRd
render_progress <- function(done, total, domain, index, n, width = 28L) {
  frac <- if (total > 0) min(1, done / total) else 1
  filled <- as.integer(round(frac * width))
  cat(sprintf(
    "\r  %-8s %2d/%-2d |%s%s| %3.0f%%",
    substr(domain, 1, 8), index, n,
    strrep("=", filled), strrep(" ", width - filled), frac * 100
  ))
  utils::flush.console()
  invisible(NULL)
}

#' Evaluate every applicable rule against every domain in a study
#'
#' The single evaluation loop behind both [check_study()] and
#' [check_dataset()], so the two can never drift apart in what they run or how
#' they report it.
#'
#' @param study A study object.
#' @param use_case Optional use case filter.
#' @param require_referenced_domains When `TRUE`, a rule that references a
#'   domain absent from `study` is skipped with a reason instead of evaluated.
#'   See `assert_referenced_domains_available()` for why this is `FALSE` for a
#'   whole study and `TRUE` for a single dataset.
#' @return `list(findings, skipped)`, see [check_study()].
#' @noRd
run_checks <- function(study, use_case = NULL, require_referenced_domains = FALSE,
                       max_records = 1000, include_deprecated = FALSE) {
  # An SDTM study is checked with the CORE 1.0 rules, a SEND or TIG study with
  # CDISC's. See rule_family().
  family <- rule_family(study$standard$product)
  if (!identical(family, .coreval_env$rule_family)) {
    return(with_rule_family(family, run_checks(
      study, use_case = use_case, require_referenced_domains = require_referenced_domains,
      max_records = max_records, include_deprecated = include_deprecated
    )))
  }
  domains <- names(study$datasets)
  # The domain each dataset belongs to, worked out once: every rule asks, for
  # every dataset. See dataset_unsplit_name().
  for (k in domains) {
    study$datasets[[k]]$unsplit <- dataset_unsplit_name(study$datasets[[k]], k)
  }
  # Per-run cache for the synthetic datasets prepare_dataset_for_rule() builds.
  # Those builders take (dataset, define, domain, study) - nothing about the
  # RULE - yet were rebuilt for every rule taking the same path. On a
  # 511,000-row study build_variable_metadata_dataset() alone was 19% of
  # runtime, because computing its null-value stats scans every variable
  # against every record, and 60 rules asked for the identical answer.
  #
  # Scoped to one sweep and torn down after, so it can never serve a stale
  # answer for a different study. Absent (NULL) outside run_checks(), which
  # leaves evaluate_rule() behaving exactly as before.
  .coreval_env$prep_cache <- new.env(parent = emptyenv())
  on.exit(.coreval_env$prep_cache <- NULL, add = TRUE)
  n_ran <- 0L
  ran_rule <- character(0)
  ran_domain <- character(0)
  all_findings <- list()
  all_skipped <- list()
  all_truncated <- list()
  # A whole-study rule type asks one question about the STUDY (e.g. "is DM
  # present anywhere?"), so it must be answered ONCE and reported under the
  # "STUDY" sentinel dataset - not re-answered for each domain the scope
  # happens to match, which would repeat the identical fact under every
  # dataset name.
  study_level_done <- character(0)

  # Worked out up front so the progress bar knows the total, and so the rule
  # list is not recomputed per domain.
  declared <- study$standard$product
  if (length(declared) != 1 || is.na(declared) || !nzchar(declared)) {
    declared <- NULL
  }
  declared_version <- study$standard$version
  if (length(declared_version) != 1 || is.na(declared_version) || !nzchar(declared_version)) {
    declared_version <- NULL
  }
  # Whether each rule's scope reaches each dataset depends on the dataset and
  # the use case only, so it is worked out once here and shared by the plan
  # and by the count of rules the standard excluded, below.
  applies <- lapply(domains, function(d) {
    vapply(.coreval_env$data$rules, rule_applies_to_domain, logical(1),
           domain = d, use_case = use_case, dataset = study$datasets[[d]],
           ig = list(standard = declared, version = declared_version))
  })
  names(applies) <- domains
  plans <- lapply(domains, function(d) {
    rule_ids_for_domain(
      d,
      use_case = use_case, dataset = study$datasets[[d]],
      standard = declared, version = declared_version,
      include_deprecated = include_deprecated, applies = applies[[d]]
    )
  })
  names(plans) <- domains

  # JSONata and JSON Schema rules answer one question about a whole USDM
  # document, so they come out of the per-dataset plans and are dealt with once
  # each below. Left in, a rule scoped to every entity was tried once per entity
  # table: a JSONata expression handed to the table evaluator, and each of the
  # four unsupported schema rules reported as unable to run 63 times over.
  document_types <- c("JSONata", "JSON Schema Check")
  document_all <- names(.coreval_env$data$rules)[vapply(
    .coreval_env$data$rules, function(r) isTRUE(r$rule_type %in% document_types),
    logical(1)
  )]
  plans <- lapply(plans, function(ids) ids[!ids %in% document_all])
  jsonata_plan <- jsonata_rules_for_study(
    study, standard = declared, version = declared_version,
    include_deprecated = include_deprecated
  )
  schema_plan <- jsonata_rules_for_study(
    study, standard = declared, version = declared_version,
    include_deprecated = include_deprecated, types = "JSON Schema Check"
  )

  # How much the standard filter cost. Scoping is right - a SENDIG rule has
  # nothing to say about an SDTM study - but it is not free, and CDISC's own
  # coverage is uneven: the general "--DTC must be valid ISO 8601" rule
  # (CORE-000547) is published for SENDIG and TIG but NOT for SDTMIG, whose
  # only equivalents are TSVAL-specific or deprecated. So declaring SDTMIG
  # genuinely stops a malformed date being reported. That must never be
  # silent, so the count is carried and the report prints it.
  excluded <- 0L
  if (!is.null(declared)) {
    wider <- lapply(domains, function(d) {
      rule_ids_for_domain(
        d,
        use_case = use_case, dataset = study$datasets[[d]],
        standard = NULL, include_deprecated = include_deprecated,
        applies = applies[[d]]
      )
    })
    # Distinct rules, not rule-and-dataset pairs: counted per pair, a USDM
    # study reported 11,379 excluded rules out of 1,054.
    excluded <- length(setdiff(unique(unlist(wider)), unique(unlist(plans))))
  }

  # A big study still takes long enough that silence reads as a hang, and
  # people reach for Ctrl-C. Off when not interactive, so test and script
  # output stays clean; `options(coreval.progress = FALSE)` turns it off.
  show_progress <- isTRUE(getOption("coreval.progress", interactive())) &&
    sum(lengths(plans)) > 0
  if (show_progress) {
    # Weighted by the number of records each domain holds, not by a plain
    # count of checks. A check against a 161,600-row AE costs hundreds of
    # times one against a 200-row SJ, so an evenly weighted bar sprints
    # through the small domains and then appears to hang on the big one.
    # Still an approximation - rules differ in cost among themselves too -
    # but it tracks elapsed time far better than counting checks.
    # The fixed cost of running one check - scope resolution, building the
    # per-rule dataset, assembling findings - is worth roughly 700 rows of
    # scanning. Measured, not guessed: across seven domains from 2 to 17,760
    # rows, cost per check fits about 0.0005s + 7.4e-7s per row, and the ratio
    # of those is ~700. Without the constant the four large domains of a test
    # study accounted for 99.96% of the weight and the bar sat at 100% while
    # three domains were still to go; with it the model tracks measured
    # elapsed time to about a percent.
    per_check_overhead <- 700
    domain_rows <- vapply(domains, function(d) {
      dt <- study$datasets[[d]]$data
      if (is.null(dt)) 1 else max(1, nrow(dt))
    }, numeric(1)) + per_check_overhead
    total_weight <- sum(lengths(plans[domains]) * domain_rows)
    done_weight <- 0
    domain_index <- 0L
    n_domains <- length(domains)
    on.exit(cat("\n"), add = TRUE)
  }

  for (domain in domains) {
    if (show_progress) {
      domain_index <- domain_index + 1L
    }
    for (rule_id in plans[[domain]]) {
      if (show_progress) {
        done_weight <- done_weight + domain_rows[[domain]]
        render_progress(done_weight, total_weight, domain, domain_index, n_domains)
      }
      rule <- .coreval_env$data$rules[[rule_id]]
      if (!rule_type_is_supported(rule$rule_type)) {
        all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = domain,
          reason = paste0("unsupported rule type: ", rule$rule_type)
        )
        next
      }
      # Refused deliberately, so it is reported as its own reason rather than
      # through the generic "evaluation failed" path below: nothing failed,
      # the rule simply asks about data that was not supplied.
      absent <- missing_referenced_domains(rule, study, domain,
                                           child = require_referenced_domains)
      if (length(absent) > 0) {
        all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = domain,
          reason = if (require_referenced_domains) {
            paste0("needs ", paste(absent, collapse = ", "),
                   ", which was not supplied - check the whole study folder to run this rule")
          } else {
            paste0("needs ", paste(absent, collapse = ", "),
                   ", which is not in this study")
          }
        )
        next
      }
      # "Is there an ADSL?" and "is the tobacco-product dataset present?" are
      # questions about what the whole study holds. Checking one dataset on its
      # own, every such rule could only answer "absent", so a single DM built in
      # code was told that ADSL and TO were missing. That is a finding about
      # data nobody supplied, which is exactly what the skip above exists to
      # refuse.
      # So, for the same reason, is any rule reported once for the whole
      # study: checking one DM built in code, "Missing Define-XML document"
      # and "At least one Trial Design Dataset is missing" were reported
      # about a study nobody supplied (CORE-002084, CORE-002056).
      if (require_referenced_domains &&
            (isTRUE(startsWith(rule$rule_type, "Domain Presence Check")) ||
               identical(rule$sensitivity, "Study"))) {
        all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = domain,
          reason = if (isTRUE(startsWith(rule$rule_type, "Domain Presence Check"))) {
            paste0("asks which datasets the whole study contains - check the whole ",
                   "study folder to run this rule")
          } else {
            "asks about the whole study - check the whole study folder to run this rule"
          }
        )
        next
      }
      # Both presence rule types answer one question about the whole study,
      # the define-based one included: reported per dataset, it repeated one
      # fact under every dataset name, against a row of the define.
      #
      # It is asked of each dataset until one answers, as CORE 1.0 asks every
      # dataset: some of these read the dataset in hand ("MIDS is there but TM
      # is not", CORE-000297), and asked of the first dataset alone, a study
      # whose first dataset was AE could never report them.
      is_study_level <- isTRUE(startsWith(rule$rule_type, "Domain Presence Check"))
      if (is_study_level && rule_id %in% study_level_done) {
        next
      }
      # A Study-sensitivity rule (CORE 1.0's "is there a define.xml",
      # "are the Trial Design datasets all here") answers once for the study
      # too. It is asked of each dataset until one answers it, since a dataset
      # can lack what the question needs, and its one finding is filed under
      # STUDY. Reported per record, CORE-002084 named every record of every
      # dataset for a study with no define.
      study_sensitivity <- identical(rule$sensitivity, "Study") && !is_study_level
      if (study_sensitivity && rule_id %in% study_level_done) {
        next
      }
      # The SAME evaluation path evaluate_rule() takes - guards, dataset
      # construction, Operations bindings and all. This used to be an inline
      # copy, and it had already drifted: it never resolved an undeclared
      # study standard from the rule, so a SEND rule run from check_dataset()
      # or check_study() was judged against SDTM Library metadata while the
      # same rule run through evaluate_rule() was not. Everything the test
      # suite and the conformance harness verify goes through
      # run_rule_on_domain(), so this must too, or they prove nothing about
      # what a user actually runs.
      outcome <- tryCatch(run_rule_on_domain(rule, study, domain), error = function(e) e)
      if (inherits(outcome, "error")) {
        all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = domain,
          reason = paste("evaluation failed:", conditionMessage(outcome))
        )
        next
      }
      n_ran <- n_ran + 1
      ran_rule <- c(ran_rule, rule_id)
      ran_domain <- c(ran_domain, domain)
      findings <- assemble_findings(
        rule, outcome$dataset, domain, outcome$violations, outcome$bindings,
        max_records = max_records
      )
      found <- attr(findings, "records_found")
      kept <- attr(findings, "records_kept") %||% length(unique(findings$Record))
      if (!is.null(found) && found > kept) {
        all_truncated[[length(all_truncated) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = domain,
          records_found = found, records_kept = kept
        )
      }
      if (nrow(findings) > 0) {
        if (study_sensitivity || is_study_level) {
          study_level_done <- c(study_level_done, rule_id)
        }
        if (is_study_level || study_sensitivity) {
          findings$Dataset <- "STUDY"
          findings$Record <- NA_integer_
        }
        findings <- fold_value_rows(findings)
        # Only where every variable came out as one record (CORE-002062).
        # CORE-002061 numbers them by position already, as the other variable
        # rules do, and renumbering moved AETERM from record 6 to 1.
        if (rule_groups_by_variable(rule) && length(unique(findings$Record)) == 1L &&
              sum(findings$Variable == "variable_name") > 1L) {
          # Each variable's first row is record 1, so all of them looked like
          # one record. Numbered like the variable table the other rules use.
          findings$Record <- cumsum(findings$Variable == "variable_name")
        }
        findings <- add_record_keys(findings, study$datasets[[domain]], domain, rule)
        findings$rule_id <- rule_id
        # The rule's own one-line statement of what is wrong. It is the single
        # most useful thing on the row - "Variable value is not in correct ISO
        # 8601 date or datetime format" tells you what to do; "CORE-000547"
        # does not - and it was being thrown away.
        findings$issue <- rule_message(rule)
        # Which findings deserve attention first. Not a CDISC severity - the
        # rules carry none - but the distinction that governs triage: a value
        # that is present and wrong is a bug, while a value that is absent may
        # be perfectly legitimate for this study.
        findings$triage <- finding_triage(findings, rule)
        all_findings[[length(all_findings) + 1]] <- findings
      }
    }
  }

  # A study with a define.xml and no datasets: the define-based presence rules
  # answer one question about the whole study ("the define says MI has data;
  # is there an MI?"), so they run once, here, since there is no dataset for
  # the loop above to run them under. Everything else needs data and does not
  # run; the report says so.
  if (length(domains) == 0 && !is.null(study$define)) {
    define_plan <- define_only_rules(declared, declared_version, include_deprecated)
    for (rule_id in define_plan) {
      rule <- .coreval_env$data$rules[[rule_id]]
      outcome <- tryCatch(run_rule_on_domain(rule, study, "STUDY"), error = function(e) e)
      if (inherits(outcome, "error")) {
        all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
          rule_id = rule_id, domain = "STUDY",
          reason = paste("evaluation failed:", conditionMessage(outcome))
        )
        next
      }
      n_ran <- n_ran + 1
      ran_rule <- c(ran_rule, rule_id)
      ran_domain <- c(ran_domain, "STUDY")
      findings <- assemble_findings(rule, outcome$dataset, "STUDY", outcome$violations,
                                    outcome$bindings, max_records = max_records)
      if (nrow(findings) > 0) {
        findings$Dataset <- "STUDY"
        findings$Record <- NA_integer_
        findings <- fold_value_rows(findings)
        findings <- add_record_keys(findings, NULL, "STUDY", rule)
        findings$rule_id <- rule_id
        findings$issue <- rule_message(rule)
        findings$triage <- finding_triage(findings, rule)
        all_findings[[length(all_findings) + 1]] <- findings
      }
    }
  }

  for (rule_id in schema_plan) {
    all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
      rule_id = rule_id, domain = "STUDY",
      reason = "unsupported rule type: JSON Schema Check"
    )
  }

  # The document-level rules, once each. A failure is a skip with its reason,
  # the same as for a table rule: an evaluator that is not installed, or an
  # expression that will not parse, is a check that did not run, never a clean
  # result.
  for (rule_id in jsonata_plan) {
    rule <- .coreval_env$data$rules[[rule_id]]
    findings <- tryCatch(
      jsonata_study_findings(rule, study, max_records = max_records),
      error = function(e) e
    )
    if (inherits(findings, "error")) {
      all_skipped[[length(all_skipped) + 1]] <- data.table::data.table(
        rule_id = rule_id, domain = "STUDY",
        reason = paste("evaluation failed:", conditionMessage(findings))
      )
      next
    }
    n_ran <- n_ran + 1
    ran_rule <- c(ran_rule, rule_id)
    ran_domain <- c(ran_domain, "STUDY")
    found <- attr(findings, "records_found")
    kept <- nrow(unique(findings[, c("Dataset", "Record")]))
    if (!is.null(found) && found > kept) {
      # Under the table the findings name, so the report and a filter find it.
      all_truncated[[length(all_truncated) + 1]] <- data.table::data.table(
        rule_id = rule_id,
        domain = if (length(unique(findings$Dataset)) == 1) findings$Dataset[[1]] else "STUDY",
        records_found = found, records_kept = kept
      )
    }
    if (nrow(findings) > 0) {
      findings <- add_record_keys(findings, NULL, "STUDY", rule)
      findings$rule_id <- rule_id
      findings$issue <- rule_message(rule)
      findings$triage <- finding_triage(findings, rule)
      all_findings[[length(all_findings) + 1]] <- findings
    }
  }

  findings <- if (length(all_findings) > 0) {
    data.table::rbindlist(all_findings)[
      , c("Dataset", "Record", "USUBJID", "SEQ", "Variable", "Value", "issue", "triage", "rule_id")
    ]
  } else {
    cbind(
      empty_findings(),
      USUBJID = character(0), SEQ = numeric(0),
      issue = character(0), triage = character(0), rule_id = character(0)
    )[
      , c("Dataset", "Record", "USUBJID", "SEQ", "Variable", "Value", "issue", "triage", "rule_id")
    ]
  }
  skipped <- if (length(all_skipped) > 0) {
    data.table::rbindlist(all_skipped)
  } else {
    data.table::data.table(rule_id = character(0), domain = character(0), reason = character(0))
  }

  truncated <- if (length(all_truncated) > 0) {
    data.table::rbindlist(all_truncated)
  } else {
    data.table::data.table(
      rule_id = character(0), domain = character(0),
      records_found = integer(0), records_kept = integer(0)
    )
  }

  # Nothing ran and nothing was even attempted: every rule was filtered away
  # before it could be tried. That is not a clean study, it is a check that
  # never happened, and it used to print as one. A USDM document declaring its
  # version as "4.0.0" matched no rule written for "4.0", ran nothing, and was
  # reported with no problems. Refuse, and say what to look at.
  if (n_ran == 0 && nrow(skipped) == 0) {
    stop(
      "no rule applies to this ",
      if (length(domains) == 1) paste0("dataset (", domains, ")") else "study",
      if (!is.null(declared)) {
        paste0(" as declared (", declared,
               if (!is.null(declared_version)) paste0(" ", declared_version), ")")
      },
      ", so nothing was checked. ",
      "Check the standard and version; list_rules(domain = ) shows the rules that exist.",
      call. = FALSE
    )
  }

  structure(
    list(findings = findings, skipped = skipped, truncated = truncated),
    class = "coreval_result",
    checks_run = n_ran,
    version = study$standard$version,
    ct_package = study$ct_package,
    version_note = study$version_note,
    ran = data.table::data.table(rule_id = ran_rule, domain = ran_domain),
    domains = domains,
    standard = declared,
    excluded_by_standard = excluded,
    define_only = length(domains) == 0 && !is.null(study$define)
  )
}

#' The define-based presence rules, for a study that has only a define.xml
#' @param standard,version The declared standard and version, or `NULL`.
#' @param include_deprecated Whether retired rules run.
#' @return Rule ids.
#' @noRd
define_only_rules <- function(standard, version, include_deprecated) {
  rules <- .coreval_env$data$rules
  keep <- vapply(rules, function(r) {
    identical(r$rule_type, "Domain Presence Check against Define XML")
  }, logical(1))
  if (!is.null(standard)) {
    keep <- keep & rules_for_standard(rules, standard, version)
  }
  if (!isTRUE(include_deprecated)) {
    keep <- keep & !vapply(rules, rule_is_retired, logical(1))
  }
  names(rules)[keep]
}

#' Say why a study folder gave no datasets, and what to do instead
#'
#' The old message told people to check the folder held .csv files, which a
#' study folder is not read from, so a folder of CSVs was refused with advice
#' to supply CSVs.
#'
#' @param folder The folder that was read, or `NULL` for a study object.
#' @return One message string.
#' @noRd
no_datasets_message <- function(folder) {
  msg <- "this study has no datasets in it, so nothing could be checked."
  if (is.null(folder)) {
    return(msg)
  }
  readable <- "[.](xpt|sas7bdat|json|ndjson)$"
  msg <- paste0(
    "no datasets found in ", folder, ", so nothing could be checked. ",
    "A study folder is read from .xpt and .sas7bdat files, Dataset-JSON ",
    "(.json, .ndjson) or a USDM .json document."
  )
  singles <- list.files(folder, pattern = "[.]csv$", ignore.case = TRUE)
  if (length(singles) > 0) {
    msg <- paste0(
      msg, " It holds ", length(singles), " .csv file",
      if (length(singles) > 1) "s", ", which are checked one at a time: ",
      "check_dataset(\"", file.path(folder, singles[[1]]), "\", standard = \"SDTMIG\")."
    )
  }
  nested <- list.files(folder, pattern = readable, ignore.case = TRUE,
                       recursive = TRUE)
  nested <- nested[dirname(nested) != "."]
  if (length(nested) > 0) {
    msg <- paste0(
      msg, " Datasets were found in a subfolder: pass \"",
      file.path(folder, dirname(nested[[1]])), "\" instead."
    )
  }
  msg
}
