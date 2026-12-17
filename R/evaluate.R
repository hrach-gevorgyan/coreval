# Substitutes a dataset's actual 2-letter domain code for a "--" variable
# name template (e.g. "--OCCUR" against domain "AE" -> "AEOCCUR"). This is a
# different use of "--" than the Domains scope wildcard (`SUPP--` etc.) -
# there it means "prefix match"; here it means "this domain's code goes
# here."
# What a "--" template actually expands to. NOT the dataset/file name: the
# reference engine uses `wildcard_replacement = ap_suffix or domain or ""`,
# where `domain` is the DOMAIN COLUMN's own value
# (sdtm_dataset_metadata.py), and its documented table spells out the
# consequence - a domain SPLIT ACROSS FILES (`QSX`, `QSXX`, both carrying
# `DOMAIN=QS`) expands `--` to `QS` for every one of them, and an
# Associated Persons dataset `APQS` expands to its `QS` suffix.
#
# Using the file name instead silently mis-resolves every "--" template on
# a split dataset (`lbae.csv` with `DOMAIN=LB` gave `LBAESEQ`, not
# `LBSEQ`), so the column simply doesn't exist and the condition quietly
# evaluates to "unresolvable" rather than checking anything. About a third
# of the tabular rules use a "--" template, and splitting a large domain across
# files is routine in real submissions, so this is a correctness bug well
# beyond the conformance fixtures.
#
# Deliberate deviation: the reference yields `""` when there is no DOMAIN
# column (SUPP/RELREC datasets), which would turn `--SEQ` into the bare
# `SEQ`. Falling back to the dataset name instead keeps the previous
# behaviour for those and never fabricates a bare, prefix-less column name.
#' The value a `"--"` variable-name template expands to for a dataset
#' @param dataset The dataset being checked (`list(data, meta)`), or `NULL`.
#' @param domain The dataset's key/file name, used as the fallback.
#' @return A single string to substitute for `"--"`.
#' @noRd
dataset_wildcard <- function(dataset, domain) {
  up <- toupper(domain)
  # An Associated Persons dataset (APQS) expands to the domain it is
  # associated with (QS), which is its own name minus the "AP" prefix.
  if (startsWith(up, "AP") && nchar(up) > 2 && !startsWith(up, "APID")) {
    return(substr(up, 3, nchar(up)))
  }
  # CORE 1.0 resolves an operation's "--" with the domain it derives from the
  # file name (sql_rule_processor.py: `domain=dataset_metadata.domain`).
  if (engine_is_core1()) {
    return(unname(core1_derive_domain(up)))
  }
  dom_col <- dataset$data[["DOMAIN"]]
  if (!is.null(dom_col) && length(dom_col) > 0) {
    # Trimmed for the same reason infer_domain() trims: an untrimmed "AE "
    # here resolves "--STDTC" to "AE STDTC", a column no dataset has, so
    # every "--" rule silently reports nothing.
    first <- trimws(as.character(dom_col[1]))
    if (!is.na(first) && nzchar(first)) {
      return(toupper(first))
    }
  }
  up
}

#' Substitute a domain code into a `"--"`-prefixed variable name template
#' @param name Variable name, possibly starting with `"--"`.
#' @param domain The value to substitute for `"--"`. Pass
#'   `dataset_wildcard()`'s result, not a raw dataset/file name - the two
#'   differ for a split or Associated Persons dataset.
#' @return The resolved variable name.
#' @noRd
resolve_var_name <- function(name, domain) {
  # ifelse() returns logical(0) - NOT character(0) - for a zero-length
  # input, since with nothing to test it never looks at the yes/no
  # branches to learn their type. That silently changes this function's
  # return type for an empty name list, and the logical(0) then errors out
  # of the next startsWith() several frames away. Reachable in practice:
  # a rule that declares no Output Variables and whose Check references
  # only `$`-bound Operations bindings (e.g. CORE-000893) yields exactly
  # that empty set, which used to crash check_study() on any study
  # containing the matching domain.
  if (length(name) == 0) {
    return(character(0))
  }
  ifelse(
    startsWith(name, "--"),
    paste0(toupper(domain), substr(name, 3, nchar(name))),
    name
  )
}

# A RELREC-joined column name can itself use a "--"-style template, but with
# "**" instead of the CURRENT domain's code - since the joined columns come
# from whichever domain RELREC actually paired this row with, which can vary
# ROW BY ROW (e.g. one FA row's RELREC partner is AE, another's is DS).
# "RELREC.**TERM" therefore means "this row's own RELREC partner domain's
# TERM variable" - confirmed against CORE-000744's real fixture, where FA
# rows linked to different AE records via RELREC report
# `RELREC.**TERM = "FATIGUE"` (AETERM) for one row and `"INJECTION SITE
# REACTION"` for another, and `RELREC.**DECOD`/`RELREC.**TRT` (AE has no
# AEDECOD/AETRT) report the literal text `"Not in dataset"` rather than
# blank/NA - a real fallback value the reference engine reports, not a
# missing-data sentinel. The literal "**" in the OUTPUT VARIABLE label is
# never resolved (results.csv's own Variable column keeps it verbatim) -
# only the per-row VALUE is domain-substituted.
#' Is `name` a RELREC-joined "**"-wildcarded variable template (e.g. "RELREC.**TERM")?
#' @param name A variable name (or vector of them).
#' @return A logical vector.
#' @noRd
is_relrec_wildcard <- function(name) {
  is.character(name) & grepl("^[^.]+\\.\\*\\*.+$", name)
}

#' Resolve a RELREC-joined "**"-wildcarded variable template to its per-row values
#'
#' Two distinct fallbacks, per the reference engine's own behavior: a row
#' with NO RELREC partner at all (or whose partner domain's schema simply
#' doesn't have this variable) resolves to a BLANK value for
#' CHECK EVALUATION purposes - confirmed necessary against CORE-000744's
#' `negative/02` fixture, where FA rows with no RELREC entry at all must
#' NOT be flagged by `not_equal_to` (a blank target/comparator is a
#' non-violation per the reference truth table, whereas comparing against a
#' fabricated non-blank placeholder string would wrongly flag every
#' unrelated row). `for_display = TRUE` instead reports the reference
#' engine's own literal `"Not in dataset"` text for a
#' schema-missing variable (e.g. AE has no AETRT) - but NOT for a row with
#' no RELREC partner, since a real violation (and therefore this value ever
#' being rendered) can't happen on such a row - confirmed against
#' CORE-000744's own reported Values, which show blank (not "Not in
#' dataset") for a variable that DOES exist in the partner's schema but
#' happens to be blank on that particular row (e.g. `RELREC.**DECOD`).
#' @param name The wildcarded name, e.g. `"RELREC.**TERM"`.
#' @param dataset The dataset being checked (post RELREC join).
#' @param for_display Report the reference engine's own `"Not in dataset"`
#'   text for a schema-missing variable, instead of blank.
#' @return A character vector, one element per row.
#' @noRd
resolve_relrec_wildcard_value <- function(name, dataset, for_display = FALSE) {
  n <- nrow(dataset$data)
  missing_text <- if (for_display) "Not in dataset" else ""
  m <- regmatches(name, regexec("^([^.]+)\\.\\*\\*(.+)$", name))[[1]]
  prefix <- m[2]
  suffix <- m[3]
  domain_col <- paste0(prefix, ".DOMAIN")
  if (!(domain_col %in% names(dataset$data))) {
    return(rep(missing_text, n))
  }
  row_domains <- toupper(dataset$data[[domain_col]])
  result <- rep("", n)
  for (d in unique(stats::na.omit(row_domains))) {
    idx <- which(row_domains == d)
    col <- paste0(prefix, ".", d, suffix)
    result[idx] <- if (col %in% names(dataset$data)) {
      as.character(dataset$data[[col]][idx])
    } else {
      missing_text
    }
  }
  result
}

# Resolves a condition's comparison target per `value_is_literal`. Returns
# NULL only if the condition has no `value` at all.
#
# The trap is subtler than "value_is_literal defaults to FALSE = column
# reference": per the reference engine's own resolution (comparator not in
# row or value_is_literal -> literal, else row[comparator]), `value` is
# tried as a column reference ONLY when a column by that exact name exists
# in the dataset; otherwise it falls back to being the literal text, even
# with value_is_literal absent. Two concrete failure modes this fixes:
#   - `value: Y` with no column named "Y" in the dataset means the literal
#     string "Y", not a failed column lookup - returning NULL (an earlier
#     version of this function did) silently turned the condition into
#     "always false," since NA propagates to FALSE.
#   - `value: [Y, N]` (a literal array, common for is_contained_by/
#     is_not_contained_by) is never a column reference regardless of
#     value_is_literal - a multi-element value simply never matches a
#     single column name, so it falls through to the literal-array case
#     here on its own; no length-based special-casing is needed. The
#     grouping operators (is_not_unique_set, ...) don't use this resolved
#     value at all - they read raw column names from `condition$value`
#     themselves via ctx$dataset, ignoring whatever this returns.
#
# A `$`-prefixed value (e.g. `$tv_visit`) refers to an Operations binding
# instead of a column - see operations.R.
# Whether a resolved comparator varies ROW BY ROW (a real column, a
# value_is_reference lookup, a grouped binding) as opposed to one value
# applying to every row (a literal, or a scalar Operations aggregate). The
# blank-comparison rules turn on that difference - a blank per-row value is
# a genuine "populated vs missing" difference, a blank aggregate means
# "could not be computed" - and LENGTH cannot distinguish them, because a
# single-row dataset makes both length 1.
#' Mark a resolved comparator as varying per row
#' @param x The resolved value.
#' @return `x`, marked so `compare_op()` can tell its provenance.
#' @noRd
as_per_row_value <- function(x) {
  attr(x, "coreval_per_row") <- TRUE
  x
}

#' Resolve a Check condition's comparison value (column reference, Operations binding, or literal)
#' @param condition One Check condition.
#' @param dataset The dataset being checked.
#' @param domain Domain code, used to resolve `"--"` templates.
#' @param bindings Operations bindings for the current rule.
#' @return The resolved value, or `NULL` if the condition has no `value`.
#' @noRd
resolve_condition_value <- function(condition, dataset, domain, bindings = list()) {
  if (is.null(condition$value)) {
    return(NULL)
  }
  # `value_is_reference` is a DOUBLE indirection: the named column holds, per
  # row, the NAME of the column actually being compared against. So with
  # `value: IDVAR, value_is_reference: true`, a row whose IDVAR is "LBSEQ"
  # compares against that row's own LBSEQ. Per the reference
  # (`_check_equality`), a name that isn't a real column yields no
  # comparator at all for that row rather than falling back to the literal
  # text. Used by the SUPP/CO/RELREC rules to check that IDVARVAL really is
  # the value of the parent variable IDVAR names.
  if (isTRUE(condition$value_is_reference)) {
    ref_name <- resolve_var_name(condition$value, domain)
    if (!(ref_name %in% names(dataset$data))) {
      return(NULL)
    }
    per_row_names <- as.character(dataset$data[[ref_name]])
    # One pass per distinct column named, not one closure call per row: a
    # SUPPLB names LBSEQ on all of its 600,000 rows.
    out <- rep(NA_character_, length(per_row_names))
    cols <- names(dataset$data)
    named <- unique(per_row_names)
    # CORE 1.0 finds the named column whatever its case (LOWER() on the
    # pivot, equal_to_operator.py); CDISC's engine needs the exact name.
    core1 <- engine_is_core1()
    found <- if (core1) cols[match(toupper(named), toupper(cols))] else cols[match(named, cols)]
    for (i in which(!is.na(found))) {
      idx <- which(per_row_names == named[i])
      # Numbers written as a number is written, not as.character()'s
      # "1e+05": a 1.0 rule may compare the two sides as text.
      out[idx] <- target_text(dataset$data[[found[i]]][idx])
    }
    # On a child merged onto its parents, 1.0 reads the column a row names from
    # the parent its RDOMAIN names where that parent's copy was kept apart
    # (QS.VISITNUM), not the bare name, which is the child's own
    # (_referenced_columns in equal_to_operator.py).
    no_column <- is.na(found[match(per_row_names, named)])
    rdomain <- if (core1) dataset$data[["RDOMAIN"]]
    if (!is.null(rdomain)) {
      qualified <- paste0(toupper(as.character(rdomain)), ".", toupper(per_row_names))
      named_q <- unique(qualified)
      found_q <- cols[match(named_q, toupper(cols))]
      for (i in which(!is.na(found_q))) {
        idx <- which(qualified == named_q[i])
        out[idx] <- target_text(dataset$data[[found_q[i]]][idx])
        no_column[idx] <- FALSE
      }
    }
    out <- as_per_row_value(out)
    if (core1) {
      attr(out, "coreval_no_column") <- no_column
    }
    return(out)
  }
  if (isTRUE(condition$value_is_literal)) {
    return(condition$value)
  }
  if (length(condition$value) == 1 && is.character(condition$value)) {
    if (startsWith(condition$value, "$")) {
      binding <- bindings[[condition$value]]
      # An operation that produced nothing. Read as NA, the comparison decided
      # nothing and the rule passed: CDISC's CORE-000783 on a SUPPAE with no
      # RDOMAIN reported a clean SUPPAE. Recorded, so where the unknown decides
      # a row the rule is refused (run_rule_on_domain()).
      if (is.null(binding)) {
        if (!is.null(.coreval_env$unresolved)) {
          .coreval_env$unresolved <- c(.coreval_env$unresolved, paste0(
            condition$value, " could not be computed for this dataset"
          ))
        }
        return(NULL)
      }
      resolved <- resolve_binding(binding, dataset)
      # CORE 1.0 reads a group column the dataset lacks as NULL, so each row
      # takes the value of the group whose key is NULL, usually none
      # (_join_group_values). Refused here, CORE-000168 skipped a PT that 1.0
      # reports in full.
      missing_groups <- setdiff(binding$group_cols, names(dataset$data))
      if (is.null(resolved) && engine_is_core1() && identical(binding$kind, "grouped") &&
            length(missing_groups) > 0) {
        padded <- dataset
        padded$data <- data.table::copy(dataset$data)
        for (g in missing_groups) data.table::set(padded$data, j = g, value = rep(NA_character_, nrow(padded$data)))
        resolved <- resolve_binding(binding, padded)
      }
      # CORE 1.0 compares with a computed value that came out empty as with a
      # blank: equal_to is FALSE, and not_equal_to is TRUE for a filled target
      # (equal_to_operator.py truth table; _is_empty_sql_operation_variable).
      # Left missing, the comparison was unknown and decided nothing.
      if (engine_is_core1() && identical(binding$kind, "scalar") &&
            condition$operator %in% c("equal_to", "not_equal_to") &&
            (length(resolved) == 0 || all(is.na(resolved)))) {
        return("")
      }
      # A grouped binding this dataset cannot be joined to: it lacks a group
      # column. The comparison is then unknown, and where the unknown decides
      # a row the rule is refused (run_rule_on_domain()) rather than read as
      # passing, which is how CORE-002101 on an SE with no ARM reported
      # nothing. CDISC's engine fails on the missing join column too.
      if (is.null(resolved) && !is.null(.coreval_env$unresolved)) {
        .coreval_env$unresolved <- c(.coreval_env$unresolved, if (length(binding$group_cols)) {
          paste0(condition$value, " is computed per ", paste(binding$group_cols, collapse = ", "),
                 ", which this dataset does not have")
        } else {
          paste0(condition$value, " came out empty for this dataset")
        })
      }
      return(resolved)
    }
    ref_name <- resolve_var_name(condition$value, domain)
    if (ref_name %in% names(dataset$data)) {
      return(as_per_row_value(dataset$data[[ref_name]]))
    }
    # An Operations id that does not start with "$". Most rules write theirs
    # as "$name" and are matched above, but CDISC.SDTMIG.CG0555-CG0560 declare
    # ids like `pkunit_terms` bare - and without this they fell through to the
    # literal-text fallback below, so `PPORRESU is_not_contained_by
    # pkunit_terms` compared the column against the seven-letter STRING
    # "pkunit_terms". Never contained by it, so every row whose PPTEST lacked
    # "norm" was reported, in the clean fixture as much as the dirty one.
    #
    # Checked AFTER the column lookup, so a real column of that name still
    # wins and nothing that already resolved can change.
    named_binding <- bindings[[condition$value]]
    if (!is.null(named_binding)) {
      return(resolve_binding(named_binding, dataset))
    }
    if (is_relrec_wildcard(ref_name)) {
      return(as_per_row_value(resolve_relrec_wildcard_value(ref_name, dataset)))
    }
  }
  condition$value
}

# A condition's `negative` field is NOT a generic "negate this result" flag,
# despite its name suggesting one - confirmed by checking every rule that
# uses it (only 4 of them) against the upstream Python
# engine's own source (`Rule.py`'s condition parsing feeds `negative`
# straight into the operator's own `value` dict, and `invalid_duration` is
# the only operator that reads it there, as a parameter meaning "allow a
# leading minus sign", per its own bundled comment "negative: true means:
# allow negative durations"). An earlier version of this function
# generically negated `result` here whenever `negative: true` was set,
# double-negating `invalid_duration`'s own already-negative-aware result
# and silently flagging a perfectly valid duration like "P40Y" as invalid.
#' Evaluate one leaf Check condition against a dataset
#' @param condition One Check condition (`name`, `operator`, optional `value`).
#' @param dataset The dataset being checked.
#' @param domain Domain code, used to resolve `"--"` templates.
#' @param bindings Operations bindings for the current rule.
#' @param study Full study object, needed only to resolve a Domain Presence
#'   Check's pseudo-field `name` (a bare domain code) against which datasets
#'   the STUDY has - `NULL` when unavailable (e.g. a unit test constructing
#'   a bare `list(data, meta)`), in which case such a condition falls back
#'   to the ordinary "not a real column" behavior.
#' @return A logical vector (recycled from scalar for dataset-level operators).
#' @noRd
evaluate_condition <- function(condition, dataset, domain, bindings = list(), study = NULL) {
  # "--" expands to the DOMAIN column's value, not the dataset/file name -
  # see dataset_wildcard(). Computed once here and carried on ctx so every
  # operator resolving its own column names (op_grouping, op_sequence, ...)
  # uses the same expansion.
  # CORE 1.0 expands a condition's "--" to the domain it derives from the
  # file name (conditions.py: `column_prefix_map`, from derive_domain()),
  # never from the DOMAIN column. Read from the column, a SUPP-- or RELREC
  # dataset carrying DM's columns from a merge expanded "--DY" to DMDY and
  # reported DM's dates under every SUPP record (CORE-000354, CORE-000529,
  # CORE-000853). Only conditions: its operations fill the standard's
  # variable lists for an AP dataset from the related domain (APEG's from EG).
  wildcard <- if (engine_is_core1() && length(domain) == 1L && nzchar(domain)) {
    unname(core1_derive_domain(toupper(domain)))
  } else {
    dataset_wildcard(dataset, domain)
  }
  # A `distinct`-style Operation resolves to ONE collection for the whole
  # dataset, not a value per row. Operators that ask "is this value in the
  # target" have to answer once and give every row the same answer; treating
  # the collection as a per-row vector compares row i against the i'th
  # distinct value, which is meaningless. Flagged here because only the
  # binding's own `kind` distinguishes it - by the time an operator sees
  # `ctx$target` it is just a character vector.
  target_is_collection <- FALSE
  # Whether the TARGET is an Operations binding rather than a dataset column.
  # `empty` turns on it: an aggregate that resolved to nothing is blank, while
  # a column's NA is not. See op_presence.R.
  target_is_binding <- FALSE
  if (is.character(condition$name) && startsWith(condition$name, "$")) {
    binding <- bindings[[condition$name]]
    name <- condition$name
    exists <- !is.null(binding)
    target <- if (exists) resolve_binding(binding, dataset) else NULL
    target_is_collection <- exists && identical(binding$kind, "scalar")
    target_is_binding <- TRUE
  } else if (is_relrec_wildcard(condition$name)) {
    # "RELREC.**TERM" as the thing checked, not only the thing compared with
    # (CORE-000744 in 1.0: `RELREC.**TERM non_empty`). Both engines build it as
    # one column of the RELREC-joined table (relrec.py renames AETERM to
    # RELREC.**TERM), so it exists when any partner domain has the variable,
    # and is blank on a row whose partner does not. Looked up as an ordinary
    # name it was never a column, and every condition on it came out FALSE.
    name <- condition$name
    m <- regmatches(name, regexec("^([^.]+)\\.\\*\\*(.+)$", name))[[1]]
    partner_cols <- grep(
      paste0("^", m[2], "\\.[A-Z]{2}", m[3], "$"), names(dataset$data), value = TRUE
    )
    exists <- length(partner_cols) > 0
    target <- if (exists) resolve_relrec_wildcard_value(name, dataset) else NULL
  } else {
    name <- resolve_var_name(condition$name, wildcard)
    exists <- name %in% names(dataset$data)
    target <- if (exists) dataset$data[[name]] else NULL

    # Domain Presence Check rules use `exists`/`not_exists` with `name` set
    # to a bare domain code (e.g. "DM", "ADSL", "SUPPDM") - a question about
    # what datasets the STUDY has, not a column in the dataset currently
    # being checked. Only takes over when the ordinary column lookup found
    # nothing, so a dataset that (implausibly) has a real column literally
    # named e.g. "DM" still wins.
    #
    # A domain split into PC1 and PC2 is present, so each dataset counts by
    # its file name and by the domain it belongs to.
    # `define.xml` names the study's define, not a column (exists_operator.py
    # in CORE 1.0: `define_xml_path`). CORE-002084 reports a submission
    # without one; read as a column it reported every record of every study.
    if (identical(name, "define.xml") && !is.null(study) &&
        condition$operator %in% c("exists", "not_exists")) {
      # A define that is there and could not be read is there: CORE 1.0 asks
      # whether the file exists.
      exists <- !is.null(study$define) || !is.null(study$define_unreadable)
    } else if (!exists && !is.null(study) && condition$operator %in% c("exists", "not_exists")) {
      present <- c(toupper(names(study$datasets)),
                   vapply(names(study$datasets), function(k) {
                     dataset_unsplit_name(study$datasets[[k]], k)
                   }, character(1), USE.NAMES = FALSE))
      exists <- toupper(name) %in% present
    }
  }

  ctx <- list(
    name = name,
    exists = exists,
    target = target,
    target_is_collection = target_is_collection,
    target_is_binding = target_is_binding,
    value = resolve_condition_value(condition, dataset, wildcard, bindings),
    n = nrow(dataset$data),
    condition = condition,
    dataset = dataset,
    wildcard = wildcard,
    domain = domain,
    # Needed by the uniqueness operators, which must see every file a
    # split domain is spread across - not just the one being checked.
    study = study,
    # The grouping operators read `condition$value` RAW (they need column
    # NAMES, not resolved values), so an Operations reference sitting in that
    # list - CORE-001034 groups by [USUBJID, --TESTCD, $TIMING_VARIABLES] -
    # has to be expanded to the columns it stands for. The reference engine
    # does this with flatten_list().
    bindings = bindings
  )

  # CORE 1.0 answers a condition naming a column the dataset lacks with FALSE
  # (postgresql_operators.py, `evaluate` and _missing_columns_for_operator):
  # never as the name's own text, and without refusing the rule. CORE-000264
  # compared MHBODSYS with the text "MHSOC" on an MH that has no MHSOC and
  # reported every record; 1.0 reports none.
  if (engine_is_core1() && core1_names_missing_column(condition, ctx)) {
    return(rep(FALSE, ctx$n))
  }
  # CDISC's engine reads the target column for every operator but these
  # (dataframe_operators.py), and a missing one raises KeyError, which skips
  # the rule ("Column not found in data", rules_engine.py). Answered here
  # with NA, it became "no violation": CORE-000303 on an LB without LBTEST
  # reported a clean pass where the engine says the rule could not run.
  # evaluate_check() carries the engine's any/all handling of it.
  if (!engine_is_core1() && !exists && !target_is_binding &&
      !is_relrec_wildcard(condition$name) &&
      # is_unique_set keeps whichever of its columns exist, the target too
      # (CORE-000580's negative/02 has no TEDUR and still expects findings).
      # The relationship operators answer for themselves (dataframe_operators.py).
      !(condition$operator %in% c("exists", "not_exists", "inconsistent_enumerated_columns",
                                  "is_unique_set", "is_not_unique_set",
                                  "is_unique_relationship", "is_not_unique_relationship",
                                  "is_inconsistent_across_dataset"))) {
    stop(structure(
      class = c("coreval_missing_column", "error", "condition"),
      list(message = paste0("needs ", name, ", which this dataset does not have"),
           call = NULL, column = name)
    ))
  }
  op_fn <- get_operator(condition$operator)
  result <- op_fn(ctx)
  # Every leaf condition must return one value per row of `dataset` -
  # documented as the contract of evaluate_check() itself, but a
  # dataset-level operator (exists/not_exists, or `equal_to` against a
  # scalar Operations binding) naturally returns a single value, not one
  # per row. Recycling here (rather than relying on evaluate_check()'s
  # `all`/`any` combinators to broadcast it against a sibling per-row
  # condition via ordinary R recycling) also covers a Check whose EVERY
  # leaf is dataset-level - confirmed necessary against CORE-000291's real
  # fixture: a Match Datasets self-join explodes the dataset to 5 rows, but
  # every one of this rule's two conditions is scalar, so the unrecycled
  # length-1 result silently produced NA (out-of-bounds logical indexing)
  # for every row past the first when collapse_exploded_violations() later
  # indexed into it by row id.
  rep_len(result, ctx$n)
}

# Walks an arbitrarily nested Check tree (all/any/not), returning a per-row
# logical vector (recycled from a scalar for dataset-level conditions like
# exists/not_exists). TRUE means the record violates the rule.
#' Recursively evaluate a Check tree (leaf condition, or `all`/`any`/`not`)
#' @param check A Check node.
#' @param dataset The dataset being checked.
#' @param domain Domain code, used to resolve `"--"` templates.
#' @param bindings Operations bindings for the current rule.
#' @param study Full study object, passed through to `evaluate_condition()`
#'   (see its docs) - `NULL` when unavailable.
#' @return A per-row logical vector; `TRUE` means the record violates the rule.
#' @noRd
evaluate_check <- function(check, dataset, domain, bindings = list(), study = NULL) {
  if (!is.null(check$name) && !is.null(check$operator)) {
    return(evaluate_condition(check, dataset, domain, bindings, study))
  }
  if (!is.null(check$all)) {
    # An operator that cannot read a value only stops the rule if the other
    # conditions select that row: the database behind CORE 1.0 tests the cheap
    # conditions first, so TS's other TSVAL rows are never cast to a date.
    # Only a condition directly under this `all`: inside an `any` or a `not`,
    # its answer is not the branch's, so the rule stops.
    unreadable <- list()
    parts <- lapply(check$all, function(part) {
      if (is.null(part$name)) {
        return(evaluate_check(part, dataset = dataset, domain = domain, bindings = bindings, study = study))
      }
      tryCatch(
        evaluate_check(part, dataset = dataset, domain = domain, bindings = bindings, study = study),
        coreval_unreadable_rows = function(e) {
          unreadable[[length(unreadable) + 1L]] <<- e
          e$result
        }
      )
    })
    result <- Reduce(`&`, parts)
    for (e in unreadable) {
      if (any(result[e$rows] %in% TRUE)) stop(e)
    }
    return(result)
  }
  if (!is.null(check$any)) {
    # CDISC's engine (business_rules engine.py) lets one branch of an `any`
    # name a missing column, counting it as no match, and skips the rule only
    # when every branch does. `all` and `not` pass the error on.
    missing <- character(0)
    parts <- lapply(check$any, function(part) {
      tryCatch(
        evaluate_check(part, dataset = dataset, domain = domain, bindings = bindings, study = study),
        coreval_missing_column = function(e) {
          missing <<- c(missing, e$column)
          NULL
        }
      )
    })
    if (length(missing) == length(check$any)) {
      stop(structure(
        class = c("coreval_missing_column", "error", "condition"),
        list(message = paste0("needs ", paste(unique(missing), collapse = ", "),
                              ", which this dataset does not have"),
             call = NULL, column = unique(missing)[[1]])
      ))
    }
    parts <- Filter(Negate(is.null), parts)
    return(Reduce(`|`, parts))
  }
  if (!is.null(check$not)) {
    return(!evaluate_check(check$not, dataset, domain, bindings, study))
  }
  # An `all:`/`any:`/`not:` written with no conditions under it parses to a
  # NULL body and falls through every branch above, so the generic message
  # would name a combinator this engine plainly does support. Say what is
  # actually wrong instead: the rule has no conditions to evaluate.
  # CORE-000536 ships exactly this - its whole Check block is `all: null`.
  if (any(names(check) %in% c("all", "any", "not"))) {
    stop(
      "the rule's Check block is empty upstream (",
      paste(names(check), collapse = ", "), " with no conditions under it)"
    )
  }
  stop("Unrecognized Check node: ", paste(names(check), collapse = ", "))
}

#' Evaluate one rule's Check against one dataset
#'
#' Internal, and deliberately not exported. It returns a raw logical vector
#' rather than findings, needs a rule record the caller has to fetch from
#' package internals, and has no story a user could follow -
#' [check_dataset()] is the supported way to check one dataset. The
#' conformance harness reaches it through `devtools::load_all()`.
#'
#' @param rule A rule record, e.g. `.coreval_env$data$rules[[id]]` or an
#'   equivalent list with `$check`.
#' @param dataset_or_study Either a single dataset entry from a study object
#'   (`list(data, meta)`, as returned inside [read_study()]'s result), or a
#'   full study object (`list(datasets, define, ct)`). A full study is
#'   required when `rule` has an `Operations` block that reads from a
#'   different domain than the one being checked (e.g. computing a
#'   `distinct` value from the `TV` dataset while evaluating `SV`).
#' @param domain The dataset's domain code (e.g. `"AE"`), used to resolve
#'   `"--"` variable name templates.
#' @return A logical vector, one element per row of the dataset being
#'   checked: `TRUE` where the record violates the rule. `NA` (from a
#'   comparison against a missing/incomparable value, or an unresolvable
#'   Operations binding) is treated as "not a confirmed violation."
#' @examples
#' data <- data.table::data.table(USUBJID = c("1", "2", "3"), AGE = c(30, 45, 130))
#' dataset <- list(data = data, meta = NULL)
#' rule <- list(check = list(
#'   name = "AGE", operator = "greater_than", value = 120, value_is_literal = TRUE
#' ))
#' evaluate_rule(rule, dataset, domain = "DM")
#' @noRd
evaluate_rule <- function(rule, dataset_or_study, domain) {
  out <- run_rule_on_domain(rule, as_study(dataset_or_study, domain), domain)
  collapse_exploded_violations(out$dataset, out$violations)
}

#' Read the SDTM Model the study's guide links to, for a CORE 1.0 rule
#'
#' CORE 1.0 takes the Model an Implementation Guide names: SDTMIG 3.2 reads
#' Model 1.4, 3.3 reads 1.7, 3.4 reads 2.0. The bundled default is 2.1, which
#' CDISC's rules keep. Read against 2.1, a 3.2 study's AERLPRC was allowed where
#' its Model has no --RLPRC (CORE-000550), and a 3.4 study's SPTOBID, new in
#' 2.1, passed where 1.0 reports it (CORE-000852, CORE-001082). Swapped for the
#' rule rather than threaded through every lookup, the way the engine flag is.
#'
#' @param study The study object.
#' @return A function that puts the default Model back.
#' @noRd
use_sdtm_model <- function(study) {
  versions <- .coreval_env$sdtm_models
  version <- gsub("-", ".", as.character(study$standard$version %||% "")[1])
  product <- toupper(as.character(study$standard$product %||% "")[1])
  pick <- if (!is.null(versions) && engine_is_core1() && identical(product, "SDTMIG") &&
                !is.na(version)) versions$ig_model[version] else NA
  if (is.null(pick) || length(pick) != 1L || is.na(pick)) {
    return(function() invisible(NULL))
  }
  old <- list(.coreval_env$model_variables, .coreval_env$model_dataset_variables)
  .coreval_env$model_variables <- versions$models[[pick]]$variables
  .coreval_env$model_dataset_variables <- versions$models[[pick]]$dataset_variables
  function() {
    .coreval_env$model_variables <- old[[1]]
    .coreval_env$model_dataset_variables <- old[[2]]
  }
}

#' Run one rule against one domain: the single evaluation path
#'
#' Extracted so `evaluate_rule()` and `run_checks()` cannot drift. They had:
#' `run_checks()` never called `study_standard_from_rule()`, so a SEND rule run
#' through `check_dataset()`/`check_study()` was still judged against SDTM
#' Library metadata - the very bug that function was added to fix, fixed only
#' on the path the tests and the conformance harness take. A test suite that
#' validates a function the shipped entry points do not call is not a safety
#' net, so both now go through here.
#'
#' The one thing callers still do differently is collapsing a Match-Datasets
#' row explosion: `evaluate_rule()` returns one logical per ORIGINAL row via
#' `collapse_exploded_violations()`, while `run_checks()` keeps the exploded
#' rows because `assemble_findings()` collapses them itself, using
#' `.coreval_row_id` to report each finding against the original record.
#'
#' @param rule A rule record.
#' @param study A study object (already normalised by `as_study()`).
#' @param domain Domain code being checked.
#' @return `list(dataset, violations, bindings)`, `violations` being a per-row
#'   logical over `dataset$data` with `NA` treated as "not a violation".
#' @noRd
run_rule_on_domain <- function(rule, study, domain) {
  # Which engine's semantics this rule was written for. Read by the few
  # operators where CDISC's engine and CORE 1.0 disagree; see rule_engine().
  previous_engine <- .coreval_env$engine
  .coreval_env$engine <- rule_engine(rule)
  on.exit(.coreval_env$engine <- previous_engine, add = TRUE)
  study <- study_standard_from_rule(study, rule)
  restore_model <- use_sdtm_model(study)
  on.exit(restore_model(), add = TRUE)
  # A TIG test case declares its sub-standard itself; the use-case lists read
  # it from here (use_case_covers_dataset()).
  if (is.null(.coreval_env$substandard) && !is.null(study$standard$substandard) &&
        !is.na(study$standard$substandard) && nzchar(study$standard$substandard)) {
    previous_sub <- .coreval_env$substandard
    .coreval_env$substandard <- toupper(study$standard$substandard)
    on.exit(.coreval_env$substandard <- previous_sub, add = TRUE)
  }
  if (identical(.coreval_env$engine, "core1")) {
    study <- core1_case_blind_study(study)
  }
  assert_rule_inputs_available(rule, study)
  assert_labels_available(rule, study, domain)
  dataset <- prepare_dataset_for_rule(rule, study, domain)
  assert_referenced_metadata_available(rule, dataset)
  bindings <- operation_bindings_for_rule(rule, study, domain, dataset)

  .coreval_env$unresolved <- character(0)
  on.exit(.coreval_env$unresolved <- NULL, add = TRUE)
  violations <- evaluate_check(rule$check, dataset, domain, bindings, study)
  # A comparison with a missing column left some row undecided: refuse the
  # rule rather than read the unknown as a pass. See unresolved_comparator().
  if (length(.coreval_env$unresolved) > 0 && anyNA(violations)) {
    stop(.coreval_env$unresolved[[1]], call. = FALSE)
  }
  violations[is.na(violations)] <- FALSE
  list(dataset = dataset, violations = violations, bindings = bindings)
}

#' The study as CORE 1.0 sees its columns, whatever their case
#'
#' CORE 1.0 keys every column by its lower-cased name (models/sql/table_schema.py,
#' `add_column()` and `get_column()`), so a CSV whose header reads `aeterm`
#' answers a rule naming AETERM. coreval matched the case written, and every
#' CORE 1.0 rule reading such a column found it missing. The rules name
#' columns in upper case, so a dataset's lower- or mixed-case column names are
#' upper-cased for a 1.0 rule. Nothing is copied: the new table holds the same
#' column vectors. The variable metadata keeps the names as written, for the
#' rules about the names themselves. Two names differing only in case are
#' left as they are.
#'
#' @param study A study object.
#' @return The study, with such datasets' column names upper-cased.
#' @noRd
core1_case_blind_study <- function(study) {
  for (k in names(study$datasets)) {
    dt <- study$datasets[[k]]$data
    if (!data.table::is.data.table(dt)) next
    cols <- names(dt)
    upper <- ifelse(startsWith(cols, "."), cols, toupper(cols))
    if (identical(upper, cols) || anyDuplicated(upper)) next
    view <- data.table::setDT(stats::setNames(as.list(dt), upper))
    study$datasets[[k]]$data <- view
  }
  study
}

#' Does a condition name a column the dataset does not have, as CORE 1.0 reads it?
#'
#' A port of `_missing_columns_for_operator()` (postgresql_operators.py). The
#' target, and `within` and `ordering`, are always column names; the value is
#' one too unless the condition says `value_is_literal` (and always with
#' `value_is_reference`), except for the pattern operators, whose value is a
#' pattern. A `$` binding, `dataset_name` and `define.xml` are never missing.
#' The presence and relationship operators that look for missing columns
#' themselves are left alone.
#'
#' @param condition One Check condition.
#' @param ctx Its operator context.
#' @return A single logical.
#' @noRd
core1_names_missing_column <- function(condition, ctx) {
  exempt <- c("exists", "not_exists", "is_unique_relationship", "is_not_unique_relationship",
              "is_ordered_subset_of", "is_not_ordered_subset_of")
  if (condition$operator %in% exempt) {
    return(FALSE)
  }
  have <- names(ctx$dataset$data)
  missing <- function(x) {
    if (!is.character(x)) return(FALSE)
    x <- x[!is.na(x) & nzchar(x)]
    x <- x[!startsWith(x, "$") & !x %in% c("dataset_name", "define.xml")]
    if (!length(x)) return(FALSE)
    resolved <- vapply(x, function(v) {
      if (is_relrec_wildcard(v)) return(v)
      resolve_var_name(v, ctx$wildcard)
    }, character(1))
    relrec <- is_relrec_wildcard(x)
    any(!relrec & !resolved %in% have)
  }
  if (!isTRUE(ctx$target_is_binding) && is.character(condition$name) && !isTRUE(ctx$exists) &&
      !condition$name %in% c("dataset_name", "define.xml")) {
    return(TRUE)
  }
  if (missing(unlist(condition$within)) || missing(unlist(condition$ordering))) {
    return(TRUE)
  }
  # Grouping keys the operator drops when absent (--CAT, --TPTNUM).
  if (condition$operator %in% c("is_unique_set", "is_not_unique_set", "is_inconsistent_across_dataset")) {
    return(FALSE)
  }
  # The sort columns are the `name` of each sort specification.
  if (condition$operator %in% c("target_is_sorted_by", "target_is_not_sorted_by")) {
    specs <- if (is.list(condition$value)) condition$value else list()
    return(missing(vapply(specs, function(sp) if (is.list(sp)) as.character(sp$name %||% "") else
      as.character(sp), character(1))))
  }
  if (grepl("regex", condition$operator, fixed = TRUE)) {
    return(FALSE)
  }
  if (isTRUE(condition$value_is_reference) || !isTRUE(condition$value_is_literal)) {
    if (missing(unlist(condition$value)) || missing(unlist(condition$version))) {
      return(TRUE)
    }
  }
  FALSE
}

#' The engine a rule was written for
#'
#' CORE 1.0 moved the SDTM rules to a new engine (verisianHQ/cdisc-rules-engine)
#' while SEND, TIG and USDM stay on CDISC's. The two read a few things
#' differently, and each rule's test cases were graded by its own engine, so a
#' rule is run the way its engine runs it:
#'
#' * `matches_regex` and `not_matches_regex`: CDISC's engine matches from the
#'   start of the value (`re.match`); 1.0 searches anywhere in it
#'   (PostgreSQL `~`).
#' * An Operations `filter` value ending in a wildcard: `&` in CDISC's engine,
#'   `%` in 1.0. Neither can serve both, since CDISC.SENDIG.190B filters on the
#'   unit `"%"` itself.
#'
#' @param rule A rule record.
#' @return `"core1"` for a rule taken from CORE 1.0's rule repository,
#'   `"cdisc"` otherwise.
#' @noRd
rule_engine <- function(rule) {
  if (identical(rule$source, "core_contributor")) "core1" else "cdisc"
}

#' Is the rule being evaluated a CORE 1.0 rule?
#' @return `TRUE` inside `run_rule_on_domain()` for a 1.0 rule.
#' @noRd
engine_is_core1 <- function() {
  identical(.coreval_env$engine, "core1")
}

#' A dataset's unsplit name as CORE 1.0 reads it: `_get_unsplit_name()`
#' @param ds One lower-case dataset name.
#' @return The lower-case unsplit name.
#' @noRd
core1_unsplit_name <- function(ds) {
  if (startsWith(ds, "relrec")) return("relrec")
  stem <- sub("[0-9]+$", "", ds)
  if (nzchar(stem) && nchar(stem) < nchar(ds) && grepl("^[a-z]+$", stem)) return(stem)
  if (!nzchar(stem)) return(ds)
  if (ds %in% c("relsub", "pooldef", "aprelsub")) return(ds)
  rest <- ds
  prefix_length <- 0L
  repeat {
    p <- c("supp", "sqap", "sq", "ap")[startsWith(rest, c("supp", "sqap", "sq", "ap"))][1]
    if (is.na(p)) break
    prefix_length <- prefix_length + nchar(p)
    rest <- substring(rest, nchar(p) + 1L)
  }
  if (nchar(rest) <= 2 || !grepl("^[a-z]+$", rest)) return(ds)
  substr(ds, 1L, prefix_length + 2L)
}

#' A dataset's domain as CORE 1.0 derives it, from its name alone
#'
#' A port of `SdtmStandardsContext.derive_domain()` and `_get_unsplit_name()`
#' (standards/sdtm_standards_context.py in verisianHQ/cdisc-rules-engine).
#' CDISC's engine reads the DOMAIN column instead, which a SUPP dataset does
#' not have.
#'
#' @param name Dataset names, e.g. `"SUPPDM"`, `"APDM"`, `"LB1"`.
#' @return Upper-case domain codes, one per name.
#' @noRd
core1_derive_domain <- function(name) {
  vapply(tolower(name), function(ds) {
    toupper(if (startsWith(ds, "supp")) {
      substr(ds, 1L, 6L)
    } else if (startsWith(ds, "sq")) {
      substr(ds, 1L, 4L)
    } else if (startsWith(ds, "relrec")) {
      "relrec"
    } else if (startsWith(ds, "relspec")) {
      "relspec"
    } else if (startsWith(ds, "relsub")) {
      "relsub"
    } else if (startsWith(ds, "ap")) {
      core1_unsplit_name(ds)
    } else {
      substr(ds, 1L, 2L)
    })
  }, character(1), USE.NAMES = FALSE)
}

#' Fill an undeclared study standard from the standard the rule targets
#'
#' `library_variables_for()` falls back to SDTMIG when a study declares no
#' standard, which is right for a study that never says otherwise but wrong
#' when the rule being run is a SEND rule: a SENDIG rule then judges the data
#' against SDTM labels, roles and types. CDISC.SENDIG.6A shows the damage -
#' every VS variable whose SEND label differs from its SDTM one
#' ("Result or Findings as Collected" vs "Result or Finding in Original
#' Units") was reported as a define.xml/Library mismatch that is not there.
#'
#' A rule states the standards it applies to, so use the first one it lists
#' when the study itself is silent. A study that DOES declare a standard is
#' never overridden - what the data says about itself always wins.
#'
#' @param study A study list.
#' @param rule A rule definition.
#' @return `study`, possibly with `standard$product` filled in.
#' @noRd
study_standard_from_rule <- function(study, rule) {
  declared <- study$standard$product %||% NA_character_
  if (!is.na(declared) && nzchar(declared)) {
    return(study)
  }
  targets <- rule$standard_versions
  if (length(targets) == 0) {
    return(study)
  }
  # Entries read "SENDIG 3.1" / "SDTMIG 3.4"; the family is everything before
  # the version. Upstream lists the base standard first, so a rule covering
  # SENDIG and SENDIG-DART resolves to SENDIG.
  product <- sub("[[:space:]].*$", "", targets[[1]])
  if (!nzchar(product)) {
    return(study)
  }
  # Version deliberately left as-is: library_variables_for() falls back to the
  # newest bundled version for the standard, which is the right default when
  # the study never said which version it follows.
  study$standard$product <- product
  study
}

# Refuses a rule whose Check names a CDISC Library pseudo-column
# (`library_variable_name`, `library_variable_role`, ...) that this package
# cannot supply - there is no bundled Library variable metadata for those.
# Without the guard, resolve_condition_value()'s "not a real column ->
# literal text" fallback silently turns the comparison into e.g.
# `define_variable_role != "library_variable_role"`, which is true for
# EVERY variable in the compliant and non-compliant case alike - the same
# fabricate-findings-from-missing-input failure the define.xml guard
# prevents. Checking against the BUILT dataset rather than a hard-coded
# rule-type list keeps this self-maintaining: add real Library metadata as
# columns later and the guard disables itself.
#' Refuse a rule referencing metadata pseudo-columns this package cannot supply
#' @param rule A rule record.
#' @param dataset The dataset built for the rule.
#' @return `invisible(NULL)`; raises an error when a reference is unresolvable.
#' @noRd
assert_referenced_metadata_available <- function(rule, dataset) {
  targets <- collect_rule_targets(rule)
  lib <- unique(targets[startsWith(targets, "library_")])
  missing <- setdiff(lib, names(dataset$data))
  if (length(missing) > 0) {
    stop(
      "needs CDISC Library variable metadata, which coreval does not bundle: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  # Define-XML fields the reader does not build. Guarded by name rather than by
  # prefix, because most define_* fields ARE built and a prefix test would
  # refuse rules that work. Without this, resolve_condition_value()'s
  # literal-text fallback turns the comparison into one against the field's own
  # NAME and the rule reports nothing - CORE-000929 did exactly that once
  # codelist_terms was implemented and stopped shielding it: CDISC's engine
  # reports FA record 2 and coreval reported none. `test-rules.R` keeps the
  # list of unbuilt pseudo-columns in step with this one.
  #
  # CORE 1.0 named eight more. Two of its rules ran and found nothing because
  # of it: CORE-002004 (define_variable_source_type) and CORE-002062
  # (variable_length). Only the Check is looked at: a field a rule merely
  # REPORTS (CDISC.SENDIG.SEND49 lists define_vlm_ccode among its Output
  # Variables) shows as blank in the finding, which is visible, not silent.
  unbuilt_fields <- c(
    "define_dataset_class", "define_dataset_is_non_standard",
    "define_key_sequence_is_unique",
    "variable_length"
  )
  checked <- collect_rule_targets(list(check = rule$check))
  unbuilt <- unique(checked[checked %in% unbuilt_fields & !checked %in% names(dataset$data)])
  if (length(unbuilt) > 0) {
    stop(
      "needs metadata coreval does not build yet: ",
      paste(unbuilt, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Refuse a label rule when the dataset carries no labels at all
#'
#' A data frame built in R has no variable labels until someone adds them, so
#' every label rule compared a blank against the Implementation Guide's label
#' and reported a mismatch: checking a DM written a minute ago, the second thing
#' the report said was that STUDYID's label was wrong. That is a statement about
#' labels nobody has written yet, not about wrong ones. A dataset with SOME
#' labels still has every blank one checked, which is where a missing label is
#' a real defect.
#'
#' @param rule A rule record.
#' @param study Full study object.
#' @param domain The dataset being checked.
#' @return `invisible(NULL)`; raises when the rule would compare absent labels.
#' @noRd
assert_labels_available <- function(rule, study, domain) {
  if (!is.list(rule$check) ||
        !("variable_label" %in% collect_check_names(rule$check))) {
    return(invisible(NULL))
  }
  # Only for data built in R. A transport file with every label blank is a
  # submission with blank labels, which CORE 1.0 reports (CORE-000398).
  if (isTRUE(study$datasets[[domain]]$submitted)) {
    return(invisible(NULL))
  }
  labels <- study$datasets[[domain]]$meta$label
  if (is.null(labels) || all(is.na(labels) | !nzchar(trimws(labels)))) {
    stop(
      "compares variable labels, and this dataset has none at all ",
      "(a data frame built in R has no labels until they are added)",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Why a study has no parsed define.xml, in words for a skip reason
#' @param study Full study object.
#' @return A string: unreadable (with why), absent, or xml2 not installed.
#' @noRd
define_absent_reason <- function(study) {
  if (!is.null(study$define_unreadable)) {
    sub("^define.xml found but not read", "a define.xml was found but could not be read",
        sub(". Rules that compare against it will be skipped.", "", study$define_unreadable, fixed = TRUE))
  } else if (define_xml_available()) {
    "no define.xml found in this study"
  } else {
    "install the 'xml2' package to enable define.xml support"
  }
}

#' Refuse a rule whose required input sources are unavailable for this study
#' @param rule A rule record.
#' @param study Full study object.
#' @return `invisible(NULL)`; raises an error when an input source is missing.
#' @noRd
assert_rule_inputs_available <- function(rule, study) {
  # A rule comparing against define.xml can only run when the study
  # actually has one (and `xml2` is installed to read it). Without it the
  # define-side pseudo-columns are absent, and
  # resolve_condition_value()'s documented "not a real column -> literal
  # text" fallback would silently turn the comparison into
  # `variable_label != "define_variable_label"` - true for every variable,
  # in the compliant and non-compliant case alike. That is worse than not
  # running the rule: it manufactures confident findings out of missing
  # input. Erroring lets callers record "could not evaluate" rather than a
  # fabricated verdict.
  # Same reasoning for Controlled Terminology. A rule asking "is this value one
  # of codelist X's terms" needs the terms; without them the `$`-binding is
  # absent and resolve_condition_value()'s literal-text fallback turns the
  # comparison into `PPORRESU is_not_contained_by "pkunit_terms"` - true for
  # every row, so every record is reported. Refusing lets the caller record
  # "could not evaluate" instead of inventing findings.
  #
  # Which CT package is never guessed. Terminology moves between releases -
  # SEX gained INTERSEX and lost UNDIFFERENTIATED - so judging a study against
  # a version it did not declare would both invent violations and hide real
  # ones. The reference takes the same position: its `-ct` argument is
  # required, and it errors without one.
  #
  # Only an operation that actually reads the study-wide package is refused.
  # `codelist_terms` asked PER ROW names the version on each row itself, in a
  # column beside the value, and never looks at the study's package at all:
  # a USDM study states the terminology version on every coded value and has no
  # TS to declare one in. Refusing those skipped 37 USDM rules for every real
  # user, while the conformance harness, which always supplies a package,
  # reported them passing.
  if (!is.null(rule$operations) && is.null(study$ct_package)) {
    needs_ct <- vapply(
      rule$operations,
      function(o) {
        if (identical(o$operator, "get_codelist_attributes")) {
          return(TRUE)
        }
        per_row <- !is.null(o$term_code) || !is.null(o$term_value) ||
          !is.null(o$term_pref_term)
        identical(o$operator, "codelist_terms") && !per_row
      },
      logical(1)
    )
    if (any(needs_ct)) {
      stop(
        "needs controlled terminology, and this study does not say which ",
        "version it follows: ",
        if (is.null(study$datasets[["TS"]])) "no TS was given" else
          "TS has no TSVCDVER naming a CDISC package that is bundled",
        ". Pass ct_package (e.g. ct_package = \"sdtmct-2026-03-27\"; ",
        "see list_ct_packages())",
        call. = FALSE
      )
    }
  }
  if (isTRUE(grepl("Define", rule$rule_type, fixed = TRUE)) && is.null(study$define)) {
    stop("rule type '", rule$rule_type, "' needs define.xml: ", define_absent_reason(study),
         call. = FALSE)
  }
  invisible(NULL)
}

# A Match Datasets join can explode one original row into several (see
# match_datasets.R) via `.coreval_row_id`. This function's callers document
# "one result per row of the dataset being checked" - i.e. per ORIGINAL
# row - so exploded per-row results collapse back via "any exploded copy of
# this row violates", matching how CORE-000097 relies on its own Check
# conditions to pick the one matching exploded row per original record.
#' Collapse per-exploded-row results back to one per original row
#' @param dataset The (possibly Match-Datasets-exploded) dataset.
#' @param result A per-row logical vector aligned to `dataset$data`.
#' @return `result` unchanged if there was no join explosion, otherwise
#'   collapsed to one value per original row (`TRUE` if any exploded copy is).
#' @noRd
collapse_exploded_violations <- function(dataset, result) {
  row_id <- dataset$data$.coreval_row_id
  if (is.null(row_id)) {
    return(result)
  }
  # Not tapply()/factor()-based: factor() sorts integer levels as text
  # ("1", "10", "2", ...), which would silently misorder rows past 9.
  vapply(seq_len(max(row_id)), function(i) any(result[row_id == i]), logical(1))
}

# Normalizes either a single dataset (list(data, meta)) or a full study
# (list(datasets, ...)) into a study, so callers can pass whichever they
# have without evaluate_rule() itself needing two code paths downstream.
#' Normalize a single dataset or a full study into a study object
#' @param dataset_or_study Either `list(data, meta)` or a full study object.
#' @param domain Domain code to key a single dataset under.
#' @return A full study object (`list(datasets = ...)`).
#' @noRd
as_study <- function(dataset_or_study, domain) {
  if (!is.null(dataset_or_study$datasets)) {
    dataset_or_study
  } else {
    list(datasets = stats::setNames(list(dataset_or_study), domain))
  }
}

# The dataset actually used for evaluation: the current domain's data with
# Match Datasets joins applied. Exposed so check_study() can build findings
# from the SAME augmented dataset evaluate_rule() checked against - using
# the un-joined dataset there would silently drop any Output Variable that
# only exists on the matched side (e.g. DM.DTHDTC).
#' Get the dataset a rule's Check should run against, with Match Datasets joins applied
#' @param rule A rule record.
#' @param study Full study object.
#' @param domain Domain code being checked.
#' @return The joined dataset, `list(data, meta)`.
#' @noRd
prepare_dataset_for_rule <- function(rule, study, domain) {
  dataset <- study$datasets[[domain]]
  # rule$rule_type is often absent on rules built directly in tests/by
  # callers (defaults to the ordinary record-level path) - %in% a vector of
  # exact strings, rather than switch(), so a NULL/missing rule_type never
  # errors. The "against Library Metadata"/"against Define XML" suffixed
  # variants describe what metadata SOURCE the Check compares against, not
  # a different "what is one row" shape - a rule can be plain "Variable
  # Metadata Check" or "... against Library Metadata" and still need the
  # exact same one-row-per-variable dataset (confirmed against CORE-000902:
  # its Check only needs the LOCAL get_model_column_order Operations
  # binding, no CDISC Library data at all, despite the "against Library
  # Metadata" label - an earlier version's exact-string match sent it down
  # the ordinary record-level path instead, where its pseudo-field
  # `variable_name` doesn't exist as a real column, silently resolving to
  # "no violation" rather than actually evaluating the rule).
  # "Value Check against Define XML Variable" is named like a record-level
  # check but its Check iterates VARIABLES - CDISC.SDTMIG.CG0097 asks whether
  # `variable_name == CMTRT` has `define_variable_is_collected == FALSE`. Left
  # off this list it took the record-level path, where `variable_name` is not
  # a real column, and silently reported no violation: the same trap the
  # comment above records for CORE-000902.
  if (isTRUE(rule$rule_type %in% c(
    "Variable Metadata Check", "Variable Metadata Check against Library Metadata",
    "Variable Metadata Check against Define XML",
    # Both sources at once. The suffix still only says what the Check
    # COMPARES against; the row model is the same one-row-per-variable.
    "Variable Metadata Check against Define XML and Library Metadata",
    "Value Check against Define XML Variable"
  ))) {
    # CORE 1.0 checks each VALUE of the dataset with its variable's define
    # fields for this rule type (values.against_define_variables), where
    # CDISC's engine has one row per variable. CORE-002001 asks whether a
    # populated --DUR value belongs to a variable the define says was not
    # collected.
    if (engine_is_core1() && identical(rule$rule_type, "Value Check against Define XML Variable")) {
      out <- value_table_for(dataset, domain)
      dv <- study$define$variables
      if (!is.null(dv) && nrow(dv) > 0) {
        own <- toupper(dv$define_dataset_name) %in%
          toupper(c(domain, dataset_unsplit_name(dataset, domain)))
        dv <- data.table::as.data.table(dv[own & !duplicated(paste(dv$define_dataset_name, dv$define_variable_name)), ])
        dv$define_dataset_name <- NULL
        dv <- dv[!duplicated(dv$define_variable_name)]
        hit <- match(out$data$variable_name, dv$define_variable_name)
        for (col in names(dv)) {
          data.table::set(out$data, j = col, value = dv[[col]][hit])
        }
      }
      return(out)
    }
    if (engine_is_core1() &&
        identical(rule$rule_type, "Variable Metadata Check against Define XML and Library Metadata")) {
      return(cached_build(
        paste0("varmeta-core1\x1f", domain),
        function() core1_define_and_library_variables(dataset, study$define, domain, study)
      ))
    }
    # The engine is part of the key: this table is built differently for 1.0
    # (class lookup, per-version Model, case-blind names), and a CDISC rule
    # run after a 1.0 one in the same study was handed 1.0's table.
    return(cached_build(
      paste0("varmeta\x1f", if (engine_is_core1()) "core1" else "cdisc", "\x1f", domain),
      function() build_variable_metadata_dataset(dataset, study$define, domain, study)
    ))
  }
  if (identical(rule$rule_type, "Domain Presence Check against Define XML")) {
    return(build_domain_list_with_define_dataset(study))
  }
  if (identical(rule$rule_type, "Define Item Metadata Check against Library Metadata")) {
    if (engine_is_core1()) {
      return(cached_build(
        paste0("defineitem-core1\x1f", domain),
        function() core1_define_items_against_library(study, domain)
      ))
    }
    return(cached_build(
      paste0("defineitem\x1f", domain),
      function() build_define_item_metadata_dataset(study, domain)
    ))
  }
  # CORE 1.0's study-wide length check: this dataset's rows of the summary
  # (global_length_summary()); the operations read the whole of it.
  if (identical(rule$rule_type, "STF Metadata Check")) {
    if (is.null(study$stf)) {
      stop("needs the study tagging file (stf.xml), and this study has none", call. = FALSE)
    }
    return(list(data = data.table::copy(study$stf), meta = NULL))
  }
  if (identical(rule$rule_type, "Global Value Check with Variable Metadata")) {
    summary <- global_length_summary(study)
    return(list(data = summary[summary$dataset_name == domain], meta = NULL))
  }
  if (identical(rule$rule_type, "Value Check against Library Metadata")) {
    return(build_value_check_against_library(dataset, study, domain))
  }
  if (identical(rule$rule_type, "Value Check against Define XML VLM")) {
    return(build_define_vlm_value_dataset(dataset, study, domain))
  }
  if (identical(rule$rule_type, "Define Item Metadata Check")) {
    return(build_define_items_dataset(study, domain))
  }
  if (identical(rule$rule_type, "Dataset Contents Check against Define XML")) {
    return(build_dataset_contents_against_define(dataset, study, domain))
  }
  if (identical(rule$rule_type, "Dataset Metadata Check")) {
    return(build_dataset_metadata_dataset(dataset, domain))
  }
  if (isTRUE(rule$rule_type %in% c("Value Check with Variable Metadata", "Value Check with Dataset Metadata"))) {
    # Shared between the rules on this dataset; see value_table_for().
    out <- value_table_for(dataset, domain)
    # The Dataset Metadata variant carries the dataset's own facts on every
    # row: ValueCheckDatasetMetadataDatasetBuilder in CDISC's engine and
    # values.with_dataset_metadata() in 1.0 both do. Without them
    # `dataset_name` in CORE-000598 is a name that is not a column, and the
    # rule found nothing on an ALB whose DOMAIN is LB.
    if (identical(rule$rule_type, "Value Check with Dataset Metadata")) {
      data.table::set(out$data, j = "dataset_name", value = domain)
      data.table::set(out$data, j = "dataset_label", value = dataset$label %||% NA_character_)
      data.table::set(out$data, j = "record_count", value = nrow(dataset$data))
    }
    return(out)
  }
  apply_match_datasets(dataset, rule, study, domain)
}

# Three rule types check metadata FACTS rather than record values, and each
# needs a genuinely different "what is one row" model than the record-level
# default - built once here, upstream of the ordinary Check-tree evaluator,
# so evaluate_check()/evaluate_condition()/assemble_findings() need no
# special-casing at all: the pseudo-field names below (variable_name,
# dataset_name, ...) just become real columns of a synthetic dataset.
#
# - Variable Metadata Check: one row per VARIABLE (from dataset$meta), e.g.
#   "variable_name longer_than 8" - confirmed against CORE-000182's real
#   fixtures, including that "Record" (for Sensitivity: Record rules) is the
#   variable's 1-based position within that dataset's variable list, exactly
#   matching _variables.csv's own row order (CORE-000569).
# - Dataset Metadata Check: a single synthetic row (the dataset-level fact is
#   constant, so N real records would just repeat it) - confirmed against
#   CORE-000357 (Sensitivity: Record), whose reference reports exactly
#   Record = 1 regardless of how many real records the dataset actually has.
# - Value Check with Variable Metadata: one row per (record, variable) pair -
#   confirmed against CORE-000867's real fixtures (multiple different
#   records flagged for the SAME variable, e.g. STUDYID). `.coreval_row_id`
#   is stamped to the ORIGINAL record number so the existing Match-Datasets-
#   style collapse-back-to-one-result-per-original-row machinery in
#   `collapse_exploded_violations()` does the right thing with zero new code.

#' Build a single-row synthetic dataset for a Dataset Metadata Check rule
#'
#' Also carries through the real dataset's own `DOMAIN` variable (its first
#' record's value) - confirmed necessary against CORE-000598 ("the dataset
#' name must begin with the DOMAIN value"), which compares `dataset_name`
#' against the real `DOMAIN` column, not a literal string - a split dataset
#' like `AB` legitimately has `DOMAIN == "LB"` inside its own data.
#' @param real_dataset The domain's real dataset (`list(data, meta)`).
#' @param domain Domain code (used as-is for `dataset_name` - matches the
#'   observed uppercase convention in reference `results.csv` Values).
#' @return A single-row synthetic dataset with columns `dataset_name` and (if present) `DOMAIN`.
#' @noRd
build_dataset_metadata_dataset <- function(real_dataset, domain) {
  cols <- list(dataset_name = domain)
  if ("DOMAIN" %in% names(real_dataset$data)) {
    cols$DOMAIN <- real_dataset$data$DOMAIN[1]
  }
  list(data = data.table::as.data.table(cols), meta = NULL)
}

# One row per dataset DECLARED IN define.xml, with `domain`/`filename`
# populated only when the study actually ships that dataset - the shape the
# reference engine's DomainListWithDefineDatasetBuilder documents:
#
#    domain  filename  define_dataset_name  define_dataset_has_no_data
#  0 AE      ae.xpt    AE                   False
#  1 EC      ec.xpt    EC                   False
#  2 SE      None      SE                   True
#
# UNVERIFIED against reference output, unlike everything else in this file:
# all 12 bundled rules of this type ship NO test fixtures at all, so there
# is no results.csv to differentially test against. They are additionally
# `Status: Draft` and carry the rule authors' own "# Is this correct?"
# comment on the rule type. The builder shape below follows the reference's
# documented example; the rules built on it should be treated as
# best-effort until upstream ships fixtures for them.
#' Build a one-row-per-define-dataset table for a Domain Presence Check against Define XML
#' @param study Full study object (needs `$define` and `$datasets`).
#' @return A synthetic dataset, one row per dataset declared in define.xml.
#' @noRd
build_domain_list_with_define_dataset <- function(study) {
  define_datasets <- study$define$datasets
  if (is.null(define_datasets) || nrow(define_datasets) == 0) {
    return(list(data = data.table::data.table(), meta = NULL))
  }
  # Match a define entry to a shipped dataset by its UNSPLIT name (the
  # DOMAIN column's value), so a domain split across several files still
  # counts as present.
  present <- vapply(names(study$datasets), function(k) {
    dataset_wildcard(study$datasets[[k]], k)
  }, character(1))

  data <- data.table::copy(define_datasets)
  idx <- match(toupper(data$define_dataset_name), toupper(present))
  # Blank, not NA, where the define declares a dataset the study does not
  # have. `empty` reads NA as not blank, so with NA every one of these rules
  # ("define.xml says DS has data, but there is no DS file") could never
  # fire; the reference's filename is None there, which it counts as empty.
  data$domain <- ifelse(is.na(idx), "", data$define_dataset_name)
  data$filename <- ifelse(is.na(idx), "", names(study$datasets)[idx])
  list(data = data, meta = NULL)
}

# One row per variable DECLARED IN define.xml for this domain, with the
# CDISC Library's own metadata for the same variable alongside. That pairing
# is the whole point of the rule type: it asks whether what define.xml says
# about a variable agrees with what the standard says (CORE-001081 compares
# roles, CORE-000494 roles and names).
#
# Driven by define.xml rather than by the data, unlike
# build_variable_metadata_dataset(): a variable can be declared in define
# and absent from the datasets, and that is exactly the sort of discrepancy
# these rules look for. A variable the Library doesn't know gets NA on the
# library side rather than being dropped.
#' Build a per-define-variable dataset for a Define Item Metadata Check
#' @param study Full study object (needs `$define`).
#' @param domain Domain code.
#' @return A synthetic dataset, one row per variable define.xml declares.
#' @noRd
build_define_item_metadata_dataset <- function(study, domain) {
  dv <- study$define$variables
  if (is.null(dv) || nrow(dv) == 0) {
    return(list(data = data.table::data.table(), meta = NULL))
  }
  dv <- dv[toupper(dv$define_dataset_name) == toupper(domain), ]
  if (nrow(dv) == 0) {
    return(list(data = data.table::data.table(), meta = NULL))
  }
  dv <- dv[!duplicated(dv$define_variable_name), ]

  data <- data.table::as.data.table(dv)
  data$define_dataset_name <- NULL

  # A CUSTOM domain has no standard to be compared against, so the library_*
  # columns are omitted entirely and the rule is reported as unevaluable
  # there - the same distinction build_variable_metadata_dataset() makes,
  # and for the same reason: judging a sponsor's own domain against the
  # generic Model flags every one of its variables. Confirmed against
  # CORE-001081's XD fixture, which expects no findings.
  if (!(toupper(domain) %in% .coreval_env$domain_classes$domain)) {
    return(list(data = data, meta = NULL))
  }

  lib <- library_variables_for(study, domain)
  i <- if (nrow(lib) > 0) {
    lib <- lib[!duplicated(lib$variable), ]
    match(dv$define_variable_name, lib$variable)
  } else {
    rep(NA_integer_, nrow(dv))
  }
  data$library_variable_name <- if (nrow(lib) > 0) lib$variable[i] else NA_character_
  data$library_variable_label <- if (nrow(lib) > 0) lib$label[i] else NA_character_
  data$library_variable_role <- if (nrow(lib) > 0) lib$role[i] else NA_character_
  data$library_variable_data_type <- if (nrow(lib) > 0) lib$type[i] else NA_character_
  data$library_variable_core <- if (nrow(lib) > 0) lib$core[i] else NA_character_
  # The codelist the Library attaches to this variable, and whether it has one
  # at all. "" rather than NA for a variable with no codelist, since the rules
  # gate on `library_variable_ccode non_empty` - NA would make that condition
  # NA rather than FALSE and the whole check would drop the row.
  #
  # Only the EXISTENCE of a codelist and its C-code, never its terms: the
  # terms are Controlled Terminology, which is far too large to bundle, so
  # rules asking what is IN a codelist still skip with a reason.
  data$library_variable_ccode <- if (nrow(lib) > 0) {
    ifelse(is.na(lib$ccode[i]), "", lib$ccode[i])
  } else {
    ""
  }
  data$library_variable_has_codelist <- nzchar(data$library_variable_ccode)

  # Same Model fallback as the variable-metadata builder: an IG's per-domain
  # list doesn't enumerate every legitimate variable, and the Model's
  # generic "--" templates cover many of them.
  #
  # The REAL dataset has to go in here, not an empty stand-in. The two copies
  # of this block had drifted: model_variables_for() resolves the Model's "--"
  # templates through dataset_wildcard(), which reads the dataset's own DOMAIN
  # column and only falls back to the name when there is no dataset to ask. An
  # empty table therefore resolved "--CHENDY" against the FILE name, so a split
  # dataset (lbae.csv, DOMAIN = LB) got "LBAECHENDY" and an Associated Persons
  # dataset got "APEGCHENDY" - columns nothing has, so the fallback quietly
  # matched nothing for exactly the datasets it was written to help.
  model <- model_variables_for(domain, study$datasets[[domain]])
  if (nrow(model) > 0) {
    m <- match(dv$define_variable_name, model$variable)
    fill <- is.na(i) & !is.na(m)
    if (any(fill)) {
      data$library_variable_name[fill] <- model$variable[m[fill]]
      data$library_variable_label[fill] <- model$label[m[fill]]
      data$library_variable_role[fill] <- model$role[m[fill]]
      data$library_variable_data_type[fill] <- model$type[m[fill]]
    }
  }
  list(data = data, meta = NULL)
}

#' Memoize a rule-independent synthetic dataset for the length of one sweep
#'
#' The builders behind `prepare_dataset_for_rule()` depend on the dataset, the
#' define and the study - not on the rule - so every rule of a given type asks
#' for the identical answer. Building it once per domain instead of once per
#' rule took `build_variable_metadata_dataset()` from 19% of a 511,000-row
#' study's runtime to almost nothing.
#'
#' The cached value is COPIED on the way out. `data.table` assigns by
#' reference, so handing the same object to 60 rules would let any operator
#' that modifies a column corrupt what every later rule sees. The copy is of a
#' table with one row per variable, which is cheap; the scan it avoids is not.
#'
#' No cache outside `run_checks()` (the environment is `NULL`), so
#' `evaluate_rule()` is unaffected.
#'
#' @param key Cache key, unique per (builder, domain).
#' @param build Zero-argument function returning `list(data, meta)`.
#' @return The built dataset.
#' @noRd
cached_build <- function(key, build) {
  cache <- .coreval_env$prep_cache
  if (is.null(cache)) {
    return(build())
  }
  hit <- cache[[key]]
  if (is.null(hit)) {
    hit <- build()
    cache[[key]] <- hit
  }
  list(
    data = if (is.null(hit$data)) NULL else data.table::copy(hit$data),
    meta = hit$meta
  )
}

#' Build a per-variable synthetic dataset for a Variable Metadata Check rule
#'
#' When the study has a define.xml, this domain's declared variable
#' metadata is joined on alongside the observed metadata, so a rule can
#' compare the two directly (e.g. CORE-000507's `variable_label
#' not_equal_to define_variable_label`). The join is by variable NAME
#' within this dataset, left from the observed side - a variable present in
#' the data but absent from define.xml gets `NA` for the define columns
#' rather than being dropped, since "declared nowhere" is itself a
#' finding some rules look for.
#' @param real_dataset The domain's real dataset (`list(data, meta)`).
#' @param define Parsed define.xml (`list(datasets, variables)`), or `NULL`.
#' @param domain Domain code, used to select this dataset's define rows.
#' @return A synthetic dataset with one row per variable.
#' @noRd
build_variable_metadata_dataset <- function(real_dataset, define = NULL, domain = NULL,
                                            study = NULL) {
  meta <- real_dataset$meta
  data <- data.table::data.table(
    variable_name = meta$variable,
    variable_label = meta$label,
    variable_data_type = meta$type
  )
  # Declared length, when the metadata has it (see build_variable_value_check_dataset()).
  if ("length" %in% names(meta) && !anyNA(meta$length)) {
    data$variable_length <- meta$length
  }

  # "Is this variable carrying any data at all?" - the reference's
  # get_variable_null_stats(): a value counts as absent when it is NA or the
  # empty string, `variable_has_empty_values` is TRUE when ANY row is absent
  # and `variable_is_empty` when EVERY row is, and a variable the dataset
  # does not have at all is both. Needed by rules that ask whether a
  # Permissible variable was declared but left unpopulated
  # (CDISC.SDTMIG.CG0015).
  null_stats <- lapply(meta$variable, function(v) {
    if (!(v %in% names(real_dataset$data))) {
      return(c(TRUE, TRUE))
    }
    absent <- is_blank(real_dataset$data[[v]])
    c(any(absent), all(absent))
  })
  data$variable_has_empty_values <- vapply(null_stats, `[`, logical(1), 1L)
  data$variable_is_empty <- vapply(null_stats, `[`, logical(1), 2L)

  # What the CDISC Library says this domain's variables SHOULD look like,
  # for whichever standard the study declares. Joined by variable name, so
  # a rule can compare observed metadata against the Library's
  # (library_variable_label, library_variable_role, ...). A variable the
  # Library doesn't know about gets NA rather than being dropped - "not in
  # the standard at all" is itself something rules look for.
  # A CUSTOM domain (one no standard defines, e.g. a sponsor's "XY") is
  # deliberately left without library_* columns, so a rule needing them is
  # reported as unevaluable for that domain rather than answered. There is
  # no standard to judge its variables against: comparing them to the
  # generic Model would flag every sponsor-specific variable as having the
  # wrong type. The reference draws the same distinction explicitly
  # (`is_custom_domain`). Confirmed against CDISC's CORE-001082, whose XY
  # fixture expects no findings at all; CORE 1.0's differs, below.
  # A SUPP-- or AP-- dataset is not custom: the Library describes it (SUPPQUAL,
  # or its parent's domain), and domain_class() knows it. Looked up in the
  # domain table alone, SUPPAE was taken for a sponsor's domain and given no
  # Library fields, and CORE 1.0's CORE-001082 was refused on every SUPP.
  # A split part (LB1) belongs to its domain: 1.0 derives LB from the name,
  # and a split LB was refused here as a sponsor's domain.
  class_key <- if (!is.null(domain) && engine_is_core1()) unname(core1_derive_domain(toupper(domain))) else domain
  is_custom <- !is.null(domain) && is.na(domain_class(class_key))
  # CORE 1.0 takes the class from the declared guide, or from a topic
  # variable (derive_class()). With neither, as for DI under SDTMIG 3.4, it
  # finds no Model class and the rule fails (get_variables_metadata_from_standard()).
  version <- study$standard$version
  if (!is_custom && engine_is_core1() && length(version) == 1 && !is.na(version) &&
        is.na(dataset_class(real_dataset, domain, list(standard = study$standard$product,
                                                       version = version)))) {
    is_custom <- TRUE
  }
  # CORE 1.0 does judge a custom domain, against the Model's variables for the
  # class its topic variable gives it (get_variables_metadata_from_standard),
  # and its CORE-001082 cases expect XYSEQ and XYDY reported by Model type.
  # Without such a class it has no Model class to read either.
  model_only <- is_custom && engine_is_core1() &&
    normalize_class(dataset_class(real_dataset, domain)) %in%
      normalize_class(c("EVENTS", "INTERVENTIONS", "FINDINGS", "FINDINGS ABOUT"))

  if (!is.null(study) && (!is_custom || model_only)) {
    # Always present the library_* columns, even when nothing resolves, so
    # a rule referencing them can be evaluated (and correctly find nothing)
    # rather than being refused outright. A known domain the Implementation
    # Guide happens not to enumerate still resolves through the Model below.
    n_vars <- length(meta$variable)
    blank <- rep(NA_character_, n_vars)
    data$library_variable_name <- blank
    data$library_variable_label <- blank
    data$library_variable_role <- blank
    data$library_variable_data_type <- blank
    data$library_variable_core <- blank

    lib <- library_variables_for(study, class_key)
    i <- rep(NA_integer_, n_vars)
    if (nrow(lib) > 0) {
      lib <- lib[!duplicated(lib$variable), ]
      i <- match(meta$variable, lib$variable)
      data$library_variable_name <- lib$variable[i]
      data$library_variable_label <- lib$label[i]
      data$library_variable_role <- lib$role[i]
      data$library_variable_data_type <- lib$type[i]
      data$library_variable_core <- lib$core[i]
    }

    # Fall back to the SDTM Model for anything the IG's per-domain list
    # doesn't enumerate. The Model's generic "--" templates cover many
    # legitimate sponsor variables (LBCHENDY from "--CHENDY"), and without
    # this they look undefined rather than being checked against the type
    # the Model specifies. Only fills gaps - the IG always wins where it
    # has an entry.
    model <- model_variables_for(domain, real_dataset)
    # CORE 1.0 takes the Model only for the four observation classes and for
    # a custom domain (get_variables_metadata_from_standard): a Special
    # Purpose, Trial Design or Relationship dataset has the guide's own list
    # alone. Filled from the Model, SE's SEENRTPT and SEDY looked defined and
    # CORE-001082 missed them.
    if (engine_is_core1() && nrow(lib) > 0 &&
          !normalize_class(dataset_class(real_dataset, domain)) %in%
            normalize_class(c("EVENTS", "INTERVENTIONS", "FINDINGS", "FINDINGS ABOUT"))) {
      model <- model[0, ]
    }
    if (nrow(model) > 0) {
      m <- match(meta$variable, model$variable)
      fill <- is.na(i) & !is.na(m)
      if (any(fill)) {
        data$library_variable_name[fill] <- model$variable[m[fill]]
        data$library_variable_label[fill] <- model$label[m[fill]]
        data$library_variable_role[fill] <- model$role[m[fill]]
        data$library_variable_data_type[fill] <- model$type[m[fill]]
      }
    }
  }
  dv <- define$variables
  if (!is.null(dv) && nrow(dv) > 0 && !is.null(domain)) {
    dv <- dv[toupper(dv$define_dataset_name) == toupper(domain), ]
    if (nrow(dv) > 0) {
      dv <- dv[!duplicated(dv$define_variable_name), ]
      data <- merge(
        data, dv,
        by.x = "variable_name", by.y = "define_variable_name",
        all.x = TRUE, sort = FALSE
      )
      # merge() reorders; restore the dataset's own variable order, which
      # is the Record number a Variable Metadata Check reports against.
      data <- data[match(meta$variable, data$variable_name), ]
      data$define_variable_name <- data$variable_name
      data$define_dataset_name <- NULL
    }
  }
  list(data = data, meta = NULL)
}

#' The define-item table CORE 1.0 builds against the Library
#'
#' A port of `define_items_against_library()` (compiler/sources/variables.py):
#' one row per variable named by the define or by the Library for this
#' domain, sorted by name, with both sides' fields. CDISC's engine builds one
#' row per define variable in define order, so the two number their records
#' differently (CORE-000929 reports CM record 72 where CDISC's reports 2).
#'
#' The Library side is 1.0's `get_variables_metadata_from_standard()`
#' (sdtm_standards_context.py): for the four general observation classes the
#' Model's variables for the class with the guide's own on top, for any other
#' class the guide's list alone, and for a domain the guide does not define
#' the Model's variables for the class its topic variable gives it. A define
#' variable neither names stays, with no Library fields. With no class at all,
#' as for DI under SDTMIG 3.3, 1.0 stops the rule ("Class metadata is not
#' found"), and so does this.
#'
#' @param study A study.
#' @param domain The domain.
#' @return A synthetic dataset.
#' @noRd
core1_define_items_against_library <- function(study, domain) {
  data <- build_define_item_metadata_dataset(study, domain)$data
  if (nrow(data) == 0) {
    return(list(data = data, meta = NULL))
  }
  data <- data[, !startsWith(names(data), "library_"), with = FALSE]
  dataset <- study$datasets[[domain]]
  code <- core1_derive_domain(domain)
  ig <- library_variables_for(study, code)
  ig <- ig[!duplicated(ig$variable), ]
  cls <- dataset_class(dataset, domain, list(standard = study$standard$product, version = study$standard$version))
  general <- normalize_class(cls) %in% normalize_class(c("EVENTS", "INTERVENTIONS", "FINDINGS", "FINDINGS ABOUT"))
  if (nrow(ig) == 0 && is.na(cls)) {
    stop("CORE 1.0 finds no class for ", toupper(domain), " in the Library, so has no variables to compare with",
         call. = FALSE)
  }
  lib <- data.frame(variable = character(0), label = character(0), role = character(0), type = character(0),
                    core = character(0), ccode = character(0), stringsAsFactors = FALSE)
  if (nrow(ig) == 0 || general) {
    model <- model_variables_for(domain, dataset)
    if (nrow(model) > 0) {
      lib <- data.frame(variable = model$variable, label = model$label, role = model$role, type = model$type,
                        core = NA_character_, ccode = NA_character_, stringsAsFactors = FALSE)
    }
  }
  if (nrow(ig) > 0) {
    ig <- data.frame(variable = ig$variable, label = ig$label, role = ig$role, type = ig$type,
                     core = ig$core, ccode = ig$ccode, stringsAsFactors = FALSE)
    lib <- rbind(lib[!toupper(lib$variable) %in% toupper(ig$variable), ], ig)
  }
  names_all <- unique(c(toupper(data$define_variable_name), toupper(lib$variable)))
  names_all <- names_all[order(names_all, method = "radix")]
  out <- data[match(names_all, toupper(data$define_variable_name))]
  at <- match(names_all, toupper(lib$variable))
  data.table::set(out, j = "library_variable_name", value = lib$variable[at])
  data.table::set(out, j = "library_variable_label", value = lib$label[at])
  data.table::set(out, j = "library_variable_role", value = lib$role[at])
  data.table::set(out, j = "library_variable_data_type", value = lib$type[at])
  data.table::set(out, j = "library_variable_core", value = lib$core[at])
  ccode <- lib$ccode[at]
  data.table::set(out, j = "library_variable_ccode", value = ifelse(is.na(ccode), "", ccode))
  data.table::set(out, j = "library_variable_has_codelist", value = nzchar(out$library_variable_ccode))
  list(data = out, meta = NULL)
}

#' Each value with its variable's Library metadata and codelist terms
#'
#' For "Value Check against Library Metadata": CORE 1.0's
#' `values.against_library()`. One row per (record, variable), with the
#' Library's fields for the variable and, where the Library gives it a
#' codelist, that codelist's terms in the study's terminology package written
#' as PostgreSQL writes a text array (`{"NOT HISPANIC OR LATINO",UNKNOWN}`),
#' sorted, which is what 1.0's rules test with is_not_substring_of. A study
#' that names no terminology package has no terms to give, and is refused.
#'
#' @param dataset The dataset being checked.
#' @param study The study.
#' @param domain The dataset's key.
#' @return A synthetic dataset.
#' @noRd
build_value_check_against_library <- function(dataset, study, domain) {
  out <- value_table_for(dataset, domain)
  lib <- library_variables_for(study, domain)
  lib <- lib[!duplicated(lib$variable), ]
  at <- match(out$data$variable_name, lib$variable)
  data.table::set(out$data, j = "library_variable_name", value = lib$variable[at])
  data.table::set(out$data, j = "library_variable_label", value = lib$label[at])
  data.table::set(out$data, j = "library_variable_role", value = lib$role[at])
  data.table::set(out$data, j = "library_variable_data_type", value = lib$type[at])
  data.table::set(out$data, j = "library_variable_core", value = lib$core[at])
  ccode <- lib$ccode[at]
  data.table::set(out$data, j = "library_variable_ccode", value = ccode)
  if (is.null(study$ct_package)) {
    stop("needs controlled terminology, and this study does not say which version it follows. ",
         "Pass ct_package (see list_ct_packages())", call. = FALSE)
  }
  tbl <- ct_codelists()
  rows <- tbl[tbl$package %in% study_ct_packages(study), ]
  pg_array <- function(terms) {
    terms <- sort(unique(terms[!is.na(terms)]), method = "radix")
    needs_quotes <- !nzchar(terms) | grepl('[{},"[:space:]]', terms) | grepl("\\", terms, fixed = TRUE) |
      toupper(terms) == "NULL"
    escaped <- gsub('"', '\\"', gsub("\\", "\\\\", terms, fixed = TRUE), fixed = TRUE)
    quoted <- ifelse(needs_quotes, paste0('"', escaped, '"'), terms)
    paste0("{", paste(quoted, collapse = ","), "}")
  }
  arrays <- vapply(split(rows$term_values, rows$codelist_code), function(tv) {
    pg_array(unlist(strsplit(tv, "\x1f", fixed = TRUE)))
  }, character(1))
  values <- unname(arrays[ccode])
  data.table::set(out$data, j = "library_variable_ccode_values", value = values)
  data.table::set(out$data, j = "library_variable_codelist_value", value = rows$codelist[match(ccode, rows$codelist_code)])
  out
}

#' Each record's value checked against the define's value-level metadata
#'
#' For "Value Check against Define XML VLM": CORE 1.0's `against_define_vlm()`
#' (compiler/sources/value_level.py). For each value-level item the define
#' gives a variable of this dataset, the records its where clause selects,
#' each with `variable_name` (the variable), `variable_value` (its value on
#' that record), the item's `define_vlm_*` fields, and the record's own
#' columns. An item whose variable the dataset lacks, or whose where clause
#' cannot be read, is skipped, as it is there.
#'
#' @param dataset The dataset being checked.
#' @param study The study.
#' @param domain The dataset's key.
#' @return A synthetic dataset, `.coreval_row_id` the record.
#' @noRd
build_define_vlm_value_dataset <- function(dataset, study, domain) {
  vlms <- study$define$vlms
  data <- dataset$data
  names_here <- toupper(c(domain, dataset_unsplit_name(dataset, domain)))
  pieces <- list()
  if (!is.null(vlms) && nrow(vlms) > 0) {
    vlms <- vlms[toupper(vlms$define_dataset_name) %in% names_here, ]
    item_cols <- setdiff(names(vlms), c("where", "define_dataset_name"))
    record_cols <- setdiff(names(data), c("variable_name", "variable_value", item_cols))
    for (i in seq_len(nrow(vlms))) {
      var <- vlms$define_variable_name[i]
      if (!var %in% names(data)) next
      hit <- vlm_where_matches(vlms$where[[i]], data)
      if (is.null(hit) || !any(hit)) next
      idx <- which(hit)
      piece <- data.table::data.table(
        .coreval_row_id = idx,
        variable_name = var,
        variable_value = as.character(data[[var]][idx])
      )
      for (col in item_cols) data.table::set(piece, j = col, value = rep(vlms[[col]][i], length(idx)))
      for (col in record_cols) data.table::set(piece, j = col, value = data[[col]][idx])
      pieces[[length(pieces) + 1]] <- piece
    }
  }
  out <- if (length(pieces)) data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE) else
    data.table::data.table(.coreval_row_id = integer(0), variable_name = character(0),
                           variable_value = character(0), define_vlm_ccode = character(0))
  list(data = out, meta = NULL)
}

#' The define.xml variables of one dataset, one row each
#'
#' For the rule type "Define Item Metadata Check": CORE 1.0's
#' `define_items()` (compiler/sources/variables.py), the define's own
#' variable metadata and nothing else, in define order. A list-valued field,
#' such as the codelist's coded values, is written as 1.0 writes it,
#' comma-joined (store.py, format_metadata_dict), and an empty one is missing.
#'
#' @param study The study.
#' @param domain The dataset's key.
#' @return A synthetic dataset.
#' @noRd
build_define_items_dataset <- function(study, domain) {
  dv <- study$define$variables
  if (is.null(dv) || nrow(dv) == 0) {
    return(list(data = data.table::data.table(), meta = NULL))
  }
  names_here <- toupper(c(domain, dataset_unsplit_name(study$datasets[[domain]], domain)))
  dv <- data.table::as.data.table(dv[toupper(dv$define_dataset_name) %in% names_here, ])
  dv <- dv[!duplicated(dv$define_variable_name)]
  dv$define_dataset_name <- NULL
  for (col in names(dv)) {
    if (is.list(dv[[col]])) {
      joined <- vapply(dv[[col]], function(v) if (length(v)) paste(v, collapse = ",") else NA_character_,
                       character(1))
      data.table::set(dv, j = col, value = joined)
    }
  }
  list(data = dv, meta = NULL)
}

#' A dataset's records with its define.xml dataset metadata on each
#'
#' A port of `contents_against_define()` (compiler/sources/records.py in CORE
#' 1.0's engine), for the rule type "Dataset Contents Check against Define
#' XML": every record, plus the dataset's own name, label and domain and the
#' define's fields for it (class, structure, IsNonStandard, ...) where the
#' dataset has no column of that name, plus `define_key_sequence_is_unique`,
#' whether the define's key variables identify the record. A key that is a
#' supplemental qualifier lives in SUPP--, so the record's qualifiers are
#' joined on and all of them count towards the key, as 1.0 counts its pivoted
#' SUPP values. IsNonStandard is kept as the define writes it, "Yes" or blank.
#'
#' @param dataset The dataset being checked.
#' @param study The study.
#' @param domain The dataset's key.
#' @return A synthetic dataset, one row per record.
#' @noRd
build_dataset_contents_against_define <- function(dataset, study, domain) {
  data <- data.table::copy(dataset$data)
  dd <- study$define$datasets
  names_here <- toupper(c(domain, dataset_unsplit_name(dataset, domain)))
  row <- if (is.null(dd)) NULL else dd[toupper(dd$define_dataset_name) %in% names_here, ][1, ]
  add <- function(col, value) {
    if (!col %in% names(data)) data.table::set(data, j = col, value = rep_len(value, nrow(data)))
  }
  add("dataset_name", toupper(domain))
  add("dataset_label", dataset$label %||% NA_character_)
  add("dataset_domain", dataset_unsplit_name(dataset, domain))
  if (!is.null(row) && nrow(row) == 1 && !is.na(row$define_dataset_name)) {
    for (col in setdiff(names(row), "define_dataset_is_non_standard")) add(col, row[[col]])
    add("define_dataset_is_non_standard", if (isTRUE(row$define_dataset_is_non_standard)) "Yes" else NA_character_)
  }
  dv <- study$define$variables
  keys <- character(0)
  if (!is.null(dv) && "define_variable_key_sequence" %in% names(dv)) {
    mine <- dv[toupper(dv$define_dataset_name) %in% names_here & !is.na(dv$define_variable_key_sequence), ]
    seq_no <- mine$define_variable_key_sequence
    keys <- mine$define_variable_name
    # A supplemental qualifier can be a key: the define gives it a KeySequence
    # on its value-level item under SUPP--, and 1.0 reads it into the parent's
    # keys (get_dataset_key_sequence(), base_define_xml_reader.py).
    vl <- study$define$vlm_keys
    if (engine_is_core1() && !is.null(vl) && nrow(vl) > 0) {
      supp_keys <- vl[toupper(vl$define_dataset_name) %in% paste0("SUPP", names_here) &
                        !is.na(vl$define_vlm_name) & !is.na(vl$define_vlm_key_sequence), ]
      seq_no <- c(seq_no, supp_keys$define_vlm_key_sequence)
      keys <- c(keys, supp_keys$define_vlm_name)
    }
    keys <- unique(keys[order(seq_no, keys)])
  }
  if (length(keys) > 0) {
    add("define_dataset_key_sequence", paste(keys, collapse = ","))
    key_data <- dataset$data
    # With a SUPP dataset, 1.0 adds each record's qualifiers, all of them, to
    # the key (records.py, _key_sequence_is_unique), whether or not a key
    # names one: two records alike in their keys but with different
    # qualifiers are different records.
    supp <- domain_dataset(study, paste0("SUPP", dataset_unsplit_name(dataset, domain)))
    if (!is.null(supp) && all(c("QNAM", "QVAL") %in% names(supp$data))) {
      key_data <- apply_supp_match(dataset, supp)$data
      qnams <- setdiff(unique(as.character(supp$data$QNAM)), NA)
      keys <- unique(c(setdiff(keys, qnams), intersect(qnams, names(key_data))))
    }
    if (!all(keys %in% names(key_data))) {
      stop("the define's key variables include ", paste(setdiff(keys, names(key_data)), collapse = ", "),
           ", which this dataset does not have", call. = FALSE)
    }
    k <- do.call(paste, c(lapply(keys, function(v) {
      x <- as.character(key_data[[v]])
      ifelse(is.na(x), "\x1eNA", x)
    }), sep = "\x1f"))
    data.table::set(data, j = "define_key_sequence_is_unique", value = !(duplicated(k) | duplicated(k, fromLast = TRUE)))
  } else {
    data.table::set(data, j = "define_key_sequence_is_unique", value = rep(TRUE, nrow(data)))
  }
  list(data = data, meta = dataset$meta)
}

#' The variable table CORE 1.0 builds against the define and the Library
#'
#' A port of `against_define_and_library()` (compiler/sources/variables.py).
#' One row per variable the define declares for this dataset, in define
#' order, then one per variable only the dataset has. A define variable the
#' dataset lacks has a blank `variable_name` and counts as empty, and a
#' dataset variable the define does not mention has no define fields. That
#' is what CORE-002006, 002030, 002077 and 002107 ask about: a variable the
#' define says was collected but the dataset does not carry. With one row per
#' dataset variable, as CDISC's engine builds it, there is no row to report.
#'
#' @inheritParams build_variable_metadata_dataset
#' @return A synthetic dataset, one row per variable, in 1.0's order.
#' @noRd
core1_define_and_library_variables <- function(real_dataset, define, domain, study) {
  built <- build_variable_metadata_dataset(real_dataset, define, domain, study)
  data <- built$data
  dv <- define$variables
  if (!is.null(dv) && nrow(dv) > 0) {
    dv <- dv[toupper(dv$define_dataset_name) == toupper(domain), ]
    dv <- dv[!duplicated(dv$define_variable_name), ]
  }
  declared <- if (is.null(dv)) character(0) else dv$define_variable_name
  if ("define_variable_name" %in% names(data)) {
    data$define_variable_name[!data$variable_name %in% declared] <- NA_character_
  }
  extra <- setdiff(declared, data$variable_name)
  if (length(extra) > 0) {
    # Built by the same builder from a dataset that has these variables in
    # its metadata and no data, so their Library and define fields are looked
    # up exactly as a present variable's are, and they count as empty.
    ghost <- list(
      data = data.table::data.table(),
      meta = data.frame(variable = extra, label = "", type = "", stringsAsFactors = FALSE)
    )
    missing <- build_variable_metadata_dataset(ghost, define, domain, study)$data
    missing$variable_label <- ""
    missing$variable_data_type <- ""
    missing$variable_name <- ""
    data <- data.table::rbindlist(list(data, missing), use.names = TRUE, fill = TRUE)
  }
  # def:HasNoData can only be "Yes" (Define-XML 2.1), so FALSE here means the
  # define did not say. 1.0 stores that as nothing, which `empty` reads as
  # empty, and CORE-002006 asks `define_variable_has_no_data empty`.
  if ("define_variable_has_no_data" %in% names(data)) {
    data$define_variable_has_no_data[data$define_variable_has_no_data %in% FALSE] <- NA
  }
  key <- ifelse(nzchar(data$variable_name), data$variable_name, data$define_variable_name)
  order_of <- c(declared, setdiff(data$variable_name, c(declared, "")))
  data <- data[order(match(key, order_of))]
  list(data = data, meta = NULL)
}

#' Build a per-(record, variable) synthetic dataset for a Value Check with Variable Metadata rule
#' @param real_dataset The domain's real dataset (`list(data, meta)`).
#' @return A synthetic dataset with columns `variable_name`/`variable_data_type`/`variable_value`,
#'   `.coreval_row_id` set to the original record number.
#' @noRd
#' The one-row-per-value table for a dataset, built once per dataset in a run
#'
#' Several rules on one dataset read the same table, and rebuilding it for
#' each was a third of a pilot run. Only the current dataset's table is kept,
#' so at most one is alive however many datasets a study has; each rule gets
#' a new table over the same column vectors, which costs no copy. Measured on
#' the pilot at ten times its size: 599s and 4.4 GB without it, 438s and
#' 4.1 GB with it. (Keeping every dataset's table, each handed out as a full
#' copy, had been measured earlier at 28% faster and 1.5 GB more, and turned
#' down.)
#'
#' @param dataset The dataset, as read.
#' @param domain Its key.
#' @return `list(data, meta)`, see build_variable_value_check_dataset().
#' @noRd
value_table_for <- function(dataset, domain) {
  cache <- .coreval_env$prep_cache
  if (is.null(cache)) {
    return(build_variable_value_check_dataset(dataset))
  }
  hit <- cache$value_table
  if (is.null(hit) || !identical(hit$domain, domain)) {
    cache$value_table <- NULL
    hit <- list(domain = domain, built = build_variable_value_check_dataset(dataset))
    cache$value_table <- hit
  }
  data <- hit$built$data
  # A new table over the same column vectors: a rule adding or replacing a
  # column changes only its own table. R copies a shared vector before
  # changing it, and nothing modifies this table's columns in place.
  shared <- data.table::setDT(stats::setNames(lapply(data, function(col) col), names(data)))
  list(data = shared, meta = hit$built$meta)
}

build_variable_value_check_dataset <- function(real_dataset) {
  meta <- real_dataset$meta
  data <- real_dataset$data
  n_records <- nrow(data)
  # Melt the DATA's own columns, not the variable-metadata rows. The
  # reference does this too - ValuesDatasetBuilder.build() is
  # `data_contents_df.melt(id_vars="row_number", var_name="variable_name",
  # value_name="variable_value")` and never opens the metadata file - and the
  # difference is not cosmetic: driving the melt from `meta` makes the whole
  # rule silently find nothing whenever the metadata is unreadable. That is
  # exactly CORE-000356's fixture, whose `_variables.csv` declares 5 column
  # names for 6 columns of data, so `meta` parses to zero rows for LB and the
  # melt came out empty - while the real violation (record 1 has STUDYID and
  # LBSEQ both blank) sat in the data all along.
  #
  # The declared type is still looked up from `meta` where it has something
  # to say, and is NA otherwise, so a column the metadata never mentions is
  # checked rather than dropped.
  variables <- names(data)
  type_of <- if (is.null(meta) || nrow(meta) == 0) {
    rep(NA_character_, length(variables))
  } else {
    meta$type[match(variables, meta$variable)]
  }
  # Built one column at a time rather than as one data.table per variable
  # rbindlist()ed together. The result is inherently big - one row per
  # (record, variable), so 27 columns of a 161,600-row AE is 4.4 million rows
  # and 123 MB - and the old shape paid for it twice, materialising 27
  # intermediate tables and then copying them all into one. That pushed R's
  # reported usage from 106 MB to 464 MB for a single call.
  if (n_records == 0 || length(variables) == 0) {
    return(list(
      data = data.table::data.table(
        .coreval_row_id = integer(0), variable_name = character(0),
        variable_data_type = character(0), variable_value = character(0)
      ),
      meta = NULL
    ))
  }
  # Declared lengths, only when the metadata has them for every variable, so
  # that a rule comparing variable_length is refused rather than answered
  # from blanks (assert_referenced_metadata_available()).
  length_of <- if (!is.null(meta) && "length" %in% names(meta)) meta$length[match(variables, meta$variable)]
  if (!is.null(length_of) && anyNA(length_of)) length_of <- NULL
  out <- list(
    data = data.table::data.table(
      .coreval_row_id = rep(seq_len(n_records), times = length(variables)),
      variable_name = rep(variables, each = n_records),
      variable_data_type = rep(type_of, each = n_records),
      # Filled segment by segment into one preallocated vector. Both
      # `unlist(lapply(...))` and the older one-table-per-variable shape held
      # every column's converted copy AND the concatenated result at the same
      # time; this holds the result plus one column. What matters for how big
      # a study fits is the SIMULTANEOUS live set, not how much is allocated
      # in total - R's high-water on a 511,000-row study was 744 MB against
      # 106 MB of actual data.
      variable_value = local({
        out <- character(n_records * length(variables))
        for (i in seq_along(variables)) {
          # A missing number is a blank value here, as a blank text cell
          # already is. Left as NA it read as "not blank" to `empty`, which
          # keeps that meaning for a join's unmatched rows, and CORE-000356
          # missed every empty LBSEQ.
          v <- data[[variables[i]]]
          if (is.numeric(v)) {
            # Each distinct number is turned into text once.
            u <- unique(v)
            v <- as.character(u)[match(v, u)]
          } else {
            v <- as.character(v)
          }
          v[is.na(v)] <- ""
          out[((i - 1L) * n_records + 1L):(i * n_records)] <- v
        }
        out
      })
    ),
    meta = NULL
  )
  if (!is.null(length_of)) {
    out$data$variable_length <- rep(length_of, each = n_records)
  }
  # How long each value is, as CORE 1.0 measures it (values.py,
  # value_length_sql): the text's length, and for a number without leading
  # zeros or the decimal point. A missing value has no length. CORE-002062
  # takes the longest per variable and compares it with variable_length.
  value_length <- integer(n_records * length(variables))
  for (i in seq_along(variables)) {
    x <- data[[variables[i]]]
    len <- if (is.numeric(x)) {
      u <- unique(x)
      nchar(gsub(".", "", sub("^0+", "", target_text(u)), fixed = TRUE))[match(x, u)]
    } else {
      nchar(as.character(x))
    }
    len[is.na(x)] <- NA_integer_
    value_length[((i - 1L) * n_records + 1L):(i * n_records)] <- len
  }
  out$data$variable_value_length <- value_length
  out
}

#' Compute a rule's Operations bindings, if it has any
#' @param rule A rule record.
#' @param study Full study object.
#' @param domain Domain code being checked.
#' @param dataset The dataset being checked.
#' @return A named list of bindings (empty if the rule has no Operations).
#' @noRd
operation_bindings_for_rule <- function(rule, study, domain, dataset) {
  if (is.null(rule$operations)) {
    return(list())
  }
  compute_operation_bindings(rule, study, domain, dataset)
}
